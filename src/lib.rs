//! Host-side compiler for the language-independent capability OS schema.
//!
//! The `cos-idl` binary covers ordinary use. Build tools with extra outputs can
//! call [`files::load`], the emitters and [`files::sync`] directly.
pub mod files;
mod hash;
pub mod model;
mod parse;
mod validate;

use model::*;
use std::fmt::Write;

/// Badge of the initial `OwnerFacet`. Object facets are numbered after it.
/// Mirrors `cos_abi::OWNER_FACET_BADGE` in ABI version 1.
const OWNER_FACET_BADGE: u64 = 1;
/// Mirrors `cos_abi::MAX_INLINE_PAYLOAD` in ABI version 1.
const MAX_INLINE_PAYLOAD: usize = 896;

pub fn snake(name: &str) -> String {
    let mut out = String::new();
    for (i, c) in name.chars().enumerate() {
        if i > 0
            && c.is_ascii_uppercase()
            && !out.ends_with('_')
            && name.as_bytes()[i - 1].is_ascii_lowercase()
        {
            out.push('_');
        }
        out.push(c.to_ascii_lowercase());
    }
    out
}

impl Module {
    /// Base name for generated files, such as `core_stream`.
    pub fn stem(&self) -> String {
        self.path.replace("::", "_")
    }
}

impl Schema {
    pub fn parse<'a>(
        sources: impl IntoIterator<Item = (&'a str, &'a str)>,
    ) -> Result<Self, String> {
        let mut modules = vec![];
        for (path, source) in sources {
            let Some((layer, name)) = path.split_once("::") else {
                return Err(format!("invalid module path {path}"));
            };
            if !matches!(layer, "internal" | "core" | "drivers" | "formats" | "apps")
                || !name.starts_with(|c: char| c.is_ascii_lowercase())
                || !name
                    .bytes()
                    .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'_')
            {
                return Err(format!("invalid module path {path}"));
            }
            modules.push(parse::parse(path, source)?);
        }
        modules.sort_by(|a, b| a.path.cmp(&b.path));
        let mut schema = Schema { modules };
        validate::validate(&mut schema)?;
        Ok(schema)
    }

    pub fn decl(&self, name: &str) -> &Decl {
        self.modules
            .iter()
            .flat_map(|m| &m.decls)
            .find(|d| d.name == name)
            .expect("resolved declaration")
    }

    fn token(&self, ty: &Type) -> String {
        match ty {
            Type::Void => "void",
            Type::Bool => "bool",
            Type::U32 => "u32",
            Type::I32 => "i32",
            Type::U64 => "u64",
            Type::U128 => "u128",
            Type::SchemaHash => "SchemaHash",
            Type::Bytes => "bytes",
            Type::Cap(None) => "cap",
            Type::Cap(Some(target)) => return format!("cap<{target}>"),
            Type::Named(name) => {
                return match &self.decl(name).kind {
                    Kind::Struct(fields) => format!(
                        "{{{}}}",
                        fields
                            .iter()
                            .map(|f| self.token(&f.ty))
                            .collect::<Vec<_>>()
                            .join(",")
                    ),
                    Kind::Enum(variants) => {
                        let mut values: Vec<_> = variants.iter().map(|(_, v)| *v).collect();
                        values.sort_unstable();
                        format!(
                            "enum(u32){{{}}}",
                            values
                                .iter()
                                .map(u32::to_string)
                                .collect::<Vec<_>>()
                                .join(",")
                        )
                    }
                    _ => unreachable!("validated value type"),
                };
            }
        }
        .to_owned()
    }

    pub fn descriptor(&self, name: &str) -> String {
        let Kind::Interface(methods) = &self.decl(name).kind else {
            panic!("expected interface {name}")
        };
        let mut out = format!("interface {name} {{\n");
        for m in methods {
            let params = m
                .params
                .iter()
                .map(|p| self.token(&p.ty))
                .collect::<Vec<_>>()
                .join(", ");
            writeln!(
                out,
                "  {}: {}({params}) -> {};",
                m.ordinal,
                m.name,
                self.token(&m.ret)
            )
            .unwrap();
        }
        out.push('}');
        out
    }

    pub fn module(&self, path: &str) -> Option<&Module> {
        self.modules.iter().find(|m| m.path == path)
    }

    pub fn hash(&self, name: &str) -> u128 {
        hash::schema_hash_128(self.descriptor(name).as_bytes())
    }
}

pub mod emit_c;
pub mod emit_rust;
