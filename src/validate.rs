//! Validate the entire import graph before handing a schema to either backend.
use std::collections::{BTreeMap, BTreeSet};

use crate::{model::*, snake};

fn unique<T: Ord + std::fmt::Display>(
    what: &str,
    values: impl Iterator<Item = T>,
) -> Result<(), String> {
    let mut seen = BTreeSet::new();
    for value in values {
        if seen.contains(&value) {
            return Err(format!("duplicate {what} '{value}'"));
        }
        seen.insert(value);
    }
    Ok(())
}

fn names<'a>(what: &str, values: impl Iterator<Item = &'a str>) -> Result<(), String> {
    unique(what, values.map(snake))
}

fn layer(path: &str) -> &str {
    path.split_once("::").unwrap().0
}

fn imports<'a>(
    module: &'a Module,
    modules: &BTreeMap<&str, &'a Module>,
    stack: &mut BTreeSet<&'a str>,
    done: &mut BTreeSet<&'a str>,
) -> Result<(), String> {
    if done.contains(module.path.as_str()) {
        return Ok(());
    }
    if !stack.insert(&module.path) {
        return Err(format!("cyclic import of {}", module.path));
    }
    names("import", module.imports.iter().map(|(_, n)| n.as_str()))?;
    for (path, name) in &module.imports {
        let from = layer(&module.path);
        let to = layer(path);
        if !(from == to || to == "core" || (from == "apps" && matches!(to, "drivers" | "formats")))
        {
            return Err(format!("{from} cannot import {path}"));
        }
        let dep = modules
            .get(path.as_str())
            .ok_or_else(|| format!("unknown module {path}"))?;
        if !dep.decls.iter().any(|decl| decl.name == *name) {
            return Err(format!("unknown import {path}::{name}"));
        }
        imports(dep, modules, stack, done)?;
    }
    stack.remove(module.path.as_str());
    done.insert(&module.path);
    Ok(())
}

impl Module {
    fn resolve<'a>(&self, schema: &'a Schema, name: &str) -> Result<&'a Kind, String> {
        if self.decls.iter().any(|d| d.name == name) || self.imports.iter().any(|(_, n)| n == name)
        {
            Ok(&schema.decl(name).kind)
        } else {
            Err(format!("unknown or unimported name '{name}'"))
        }
    }

    fn interface(&self, schema: &Schema, name: &str) -> Result<(), String> {
        if !matches!(self.resolve(schema, name)?, Kind::Interface(_)) {
            return Err(format!("expected an interface, found '{name}'"));
        }
        Ok(())
    }

    fn check_type(&self, schema: &Schema, ty: &Type) -> Result<(), String> {
        match ty {
            Type::Cap(Some(n))
                if !matches!(self.resolve(schema, n)?, Kind::Interface(_) | Kind::Opaque) =>
            {
                Err(format!("'{n}' is not a capability type"))
            }
            Type::Named(n)
                if !matches!(self.resolve(schema, n)?, Kind::Struct(_) | Kind::Enum(_)) =>
            {
                Err(format!("'{n}' is not a value type"))
            }
            _ => Ok(()),
        }
    }

    fn validate_decl(&self, schema: &Schema, decl: &Decl) -> Result<(), String> {
        let nonempty = |n| {
            if n == 0 {
                Err(format!("empty declaration '{}'", decl.name))
            } else {
                Ok(())
            }
        };
        match &decl.kind {
            Kind::Opaque => Ok(()),
            Kind::Const(ty, value) => match ty {
                Type::I32 if i32::try_from(*value).is_ok() => Ok(()),
                Type::U32 if u32::try_from(*value).is_ok() => Ok(()),
                Type::U64 if u64::try_from(*value).is_ok() => Ok(()),
                _ => Err("expected an in-range i32, u32 or u64 constant".into()),
            },
            Kind::Enum(variants) => {
                nonempty(variants.len())?;
                names("variant", variants.iter().map(|(n, _)| n.as_str()))?;
                unique("discriminant", variants.iter().map(|(_, v)| v))
            }
            Kind::Struct(fields) => {
                nonempty(fields.len())?;
                names("field", fields.iter().map(|f| f.name.as_str()))?;
                for field in fields {
                    if matches!(field.ty, Type::Void | Type::Bytes | Type::Cap(_)) {
                        return Err(format!(
                            "field '{}' requires a fixed-size value",
                            field.name
                        ));
                    }
                    self.check_type(schema, &field.ty)?;
                }
                Ok(())
            }
            Kind::Interface(methods) => {
                nonempty(methods.len())?;
                names("method", methods.iter().map(|m| m.name.as_str()))?;
                unique("ordinal", methods.iter().map(|m| m.ordinal))?;
                for m in methods {
                    if m.ordinal == 0 {
                        return Err("method ordinals must be positive".into());
                    }
                    names("parameter", m.params.iter().map(|p| p.name.as_str()))?;
                    if m.params
                        .iter()
                        .filter(|p| matches!(p.ty, Type::Cap(_)))
                        .count()
                        > 1
                    {
                        return Err(format!("{} accepts more than one capability", m.name));
                    }
                    if m.ret == Type::Bytes
                        && !m
                            .params
                            .iter()
                            .any(|p| p.name == "max_len" && p.ty == Type::U32)
                    {
                        return Err(format!("{} requires a max_len: u32 parameter", m.name));
                    }
                    for p in &m.params {
                        if p.ty == Type::Void {
                            return Err("void is return-only".into());
                        }
                        self.check_type(schema, &p.ty)?;
                    }
                    self.check_type(schema, &m.ret)?;
                }
                Ok(())
            }
            Kind::Object(facets) => {
                nonempty(facets.len())?;
                names("facet", facets.iter().map(|f| f.name.as_str()))?;
                unique("facet interface", facets.iter().map(|f| &f.interface))?;
                for f in facets {
                    if f.roles == 0 {
                        return Err("facet must have at least one role".into());
                    }
                    self.interface(schema, &f.interface)?;
                }
                Ok(())
            }
            Kind::Process(slots) => {
                nonempty(slots.len())?;
                names("slot", slots.iter().map(|s| s.name.as_str()))?;
                unique("slot index", slots.iter().map(|s| s.index))?;
                for s in slots {
                    self.interface(schema, &s.interface)?;
                }
                Ok(())
            }
            Kind::Passive(name) => self.interface(schema, name),
        }
    }
}

// Cache sizes so repeated nested values cannot cause exponential expansion.
// Even a frame with zero-length byte strings must fit the inline wire limit.
fn width(
    schema: &Schema,
    ty: &Type,
    sizes: &mut BTreeMap<String, Option<usize>>,
) -> Result<usize, String> {
    let size = match ty {
        Type::Void | Type::Cap(_) => 0,
        Type::Bool => 1,
        Type::U32 | Type::I32 | Type::Bytes => 4,
        Type::U64 => 8,
        Type::U128 | Type::SchemaHash => 16,
        Type::Named(name) => {
            if let Some(size) = sizes.get(name) {
                return size.ok_or_else(|| format!("recursive struct '{name}'"));
            }
            sizes.insert(name.clone(), None);
            let mut size = 0;
            if let Kind::Struct(fields) = &schema.decl(name).kind {
                for field in fields {
                    size += width(schema, &field.ty, sizes)?;
                    if size > cos_abi::MAX_INLINE_PAYLOAD {
                        return Err(format!("{name} exceeds inline payload limit"));
                    }
                }
            } else {
                size = 4;
            }
            sizes.insert(name.clone(), Some(size));
            size
        }
    };
    Ok(size)
}

pub fn validate(schema: &mut Schema) -> Result<(), String> {
    let mut modules = BTreeMap::new();
    let mut symbols = BTreeMap::new();
    let mut grants = BTreeSet::new();
    for module in &schema.modules {
        if modules.insert(module.path.as_str(), module).is_some() {
            return Err(format!("duplicate module {}", module.path));
        }
        for decl in &module.decls {
            if matches!(
                decl.name.as_str(),
                "void" | "cap" | "bytes" | "bool" | "u32" | "i32" | "u64" | "u128" | "SchemaHash"
            ) {
                return Err(format!(
                    "{}: reserved type name {}",
                    decl.location, decl.name
                ));
            }
            if let Some(prev) = symbols.insert(snake(&decl.name), &decl.location) {
                return Err(format!(
                    "{}: duplicate binding '{}' (first at {prev})",
                    decl.location, decl.name
                ));
            }
            if let Kind::Interface(methods) = &decl.kind
                && methods
                    .iter()
                    .any(|m| m.params.iter().any(|p| matches!(p.ty, Type::Cap(_))))
            {
                grants.insert(decl.name.clone());
            }
        }
    }
    let mut done = BTreeSet::new();
    for module in &schema.modules {
        imports(module, &modules, &mut BTreeSet::new(), &mut done)
            .map_err(|e| format!("idl/{}.cos:1:1: {e}", module.path.replace("::", "/")))?;
        for decl in &module.decls {
            module
                .validate_decl(schema, decl)
                .map_err(|e| format!("{}: {}: {e}", decl.location, decl.name))?;
        }
    }
    let mut sizes = BTreeMap::new();
    for decl in schema.modules.iter().flat_map(|m| &m.decls) {
        let mut measure = |ty: &Type| {
            width(schema, ty, &mut sizes).map_err(|e| format!("{}: {e}", decl.location))
        };
        match &decl.kind {
            Kind::Struct(_) => {
                measure(&Type::Named(decl.name.clone()))?;
            }
            Kind::Interface(methods) => {
                for m in methods {
                    let mut request = 0;
                    for p in &m.params {
                        request += measure(&p.ty)?;
                    }
                    if request > cos_abi::MAX_INLINE_PAYLOAD {
                        return Err(format!(
                            "{}: {} exceeds inline payload limit",
                            decl.location, m.name
                        ));
                    }
                }
            }
            _ => {}
        }
    }
    for decl in schema.modules.iter_mut().flat_map(|m| &mut m.decls) {
        if let Kind::Object(facets) = &mut decl.kind {
            for facet in facets {
                facet.grant = grants.contains(&facet.interface);
            }
        }
    }
    Ok(())
}
