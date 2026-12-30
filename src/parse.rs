//! Recursive descent over ASCII tokens. Comments can contain arbitrary UTF-8.
use crate::model::*;

struct Parser<'a> {
    file: &'a str,
    source: &'a str,
    rest: &'a str,
}

pub fn parse(path: &str, source: &str) -> Result<Module, String> {
    let file = format!("idl/{}.cos", path.replace("::", "/"));
    let mut parser = Parser {
        file: &file,
        source,
        rest: source,
    };
    parser.skip();
    parser.module(path)
}

impl Parser<'_> {
    fn location(&self) -> String {
        let prefix = &self.source[..self.source.len() - self.rest.len()];
        let line = 1 + prefix.matches('\n').count();
        let col = 1 + prefix.rsplit('\n').next().unwrap().len();
        format!("{}:{line}:{col}", self.file)
    }

    fn error(&self, expected: &str) -> String {
        format!(
            "{}: expected {expected}, found {:?} instead",
            self.location(),
            self.token()
        )
    }

    fn skip(&mut self) {
        self.rest = self.rest.trim_start();
        while self.rest.starts_with("//") {
            self.rest = self
                .rest
                .split_once('\n')
                .map_or("", |(_, tail)| tail.trim_start());
        }
    }

    fn token(&self) -> &str {
        if self.rest.starts_with("::") || self.rest.starts_with("->") {
            return &self.rest[..2];
        }
        let len = self
            .rest
            .bytes()
            .take_while(|b| b.is_ascii_alphanumeric() || *b == b'_')
            .count();
        if len == 0 {
            &self.rest[..self.rest.chars().next().map_or(0, char::len_utf8)]
        } else {
            &self.rest[..len]
        }
    }

    fn eat(&mut self, token: &str) -> bool {
        if self.token() != token {
            return false;
        }
        self.rest = &self.rest[token.len()..];
        self.skip();
        true
    }

    fn expect(&mut self, token: &str) -> Result<(), String> {
        if self.eat(token) {
            Ok(())
        } else {
            Err(self.error(token))
        }
    }

    fn ident(&mut self) -> Result<String, String> {
        let name = self.token();
        if !name.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
            || name.starts_with("__")
            || matches!(name, "_" | "self" | "Self" | "super" | "crate")
        {
            return Err(self.error("an identifier"));
        }
        let name = name.to_owned();
        self.eat(&name);
        Ok(name)
    }

    fn number<T: std::str::FromStr>(&mut self) -> Result<T, String> {
        let token = self.token().to_owned();
        let n = token
            .parse()
            .map_err(|_| self.error("an in-range decimal integer"))?;
        self.eat(&token);
        Ok(n)
    }

    fn ty(&mut self) -> Result<Type, String> {
        Ok(match self.ident()?.as_str() {
            "void" => Type::Void,
            "bool" => Type::Bool,
            "u32" => Type::U32,
            "i32" => Type::I32,
            "u64" => Type::U64,
            "u128" => Type::U128,
            "SchemaHash" => Type::SchemaHash,
            "bytes" => Type::Bytes,
            "cap" if self.eat("<") => {
                let target = self.ident()?;
                self.expect(">")?;
                Type::Cap(Some(target))
            }
            "cap" => Type::Cap(None),
            name => Type::Named(name.into()),
        })
    }

    fn list<T>(
        &mut self,
        end: &str,
        mut item: impl FnMut(&mut Self) -> Result<T, String>,
    ) -> Result<Vec<T>, String> {
        let mut items = vec![];
        while !self.eat(end) {
            items.push(item(self)?);
            if !self.eat(",") {
                self.expect(end)?;
                break;
            }
        }
        Ok(items)
    }

    fn field(&mut self) -> Result<Field, String> {
        let name = self.ident()?;
        self.expect(":")?;
        Ok(Field {
            name,
            ty: self.ty()?,
        })
    }

    fn declaration(&mut self) -> Result<Decl, String> {
        let location = self.location();
        let keyword = self.ident()?;
        let name = self.ident()?;
        let kind = match keyword.as_str() {
            "opaque" => {
                self.expect(";")?;
                Kind::Opaque
            }
            "const" => {
                self.expect(":")?;
                let ty = self.ty()?;
                self.expect("=")?;
                let negative = self.eat("-");
                let value = self.number::<i128>()?;
                self.expect(";")?;
                Kind::Const(ty, if negative { -value } else { value })
            }
            "enum" => {
                self.expect(":")?;
                self.expect("u32")?;
                self.expect("{")?;
                Kind::Enum(self.list("}", |p| {
                    let name = p.ident()?;
                    p.expect("=")?;
                    Ok((name, p.number()?))
                })?)
            }
            "struct" => {
                self.expect("{")?;
                Kind::Struct(self.list("}", Self::field)?)
            }
            "interface" => {
                self.expect("{")?;
                let mut methods = vec![];
                while !self.eat("}") {
                    let ordinal = self.number()?;
                    self.expect(":")?;
                    let name = self.ident()?;
                    self.expect("(")?;
                    let params = self.list(")", Self::field)?;
                    self.expect("->")?;
                    let ret = self.ty()?;
                    self.expect(";")?;
                    methods.push(Method {
                        ordinal,
                        name,
                        params,
                        ret,
                    });
                }
                methods.sort_by_key(|m| m.ordinal);
                Kind::Interface(methods)
            }
            "object" => {
                self.expect("{")?;
                let mut facets = vec![];
                let mut badge = cos_abi::OWNER_FACET_BADGE + 1;
                while !self.eat("}") {
                    self.expect("facet")?;
                    let name = self.ident()?;
                    self.expect(":")?;
                    let interface = self.ident()?;
                    let roles = if self.eat("[") {
                        let n = self.number()?;
                        self.expect("]")?;
                        n
                    } else {
                        1
                    };
                    self.expect(";")?;
                    facets.push(Facet {
                        name,
                        interface,
                        roles,
                        badge,
                        grant: false,
                    });
                    badge += u64::from(roles);
                }
                Kind::Object(facets)
            }
            "process" => {
                self.expect("{")?;
                let mut slots = vec![];
                while !self.eat("}") {
                    self.expect("slot")?;
                    let index = self.number()?;
                    let Field { name, ty } = self.field()?;
                    let Type::Cap(Some(interface)) = ty else {
                        return Err(format!("{location}: slot {name} requires cap<Interface>"));
                    };
                    self.expect(";")?;
                    slots.push(Slot {
                        index,
                        name,
                        interface,
                    });
                }
                Kind::Process(slots)
            }
            "passive" => {
                self.expect("{")?;
                self.expect("interface")?;
                let interface = self.ident()?;
                self.expect(";")?;
                self.expect("}")?;
                Kind::Passive(interface)
            }
            _ => return Err(format!("{location}: unknown declaration '{keyword}'")),
        };
        Ok(Decl {
            name,
            kind,
            location,
        })
    }

    fn module(&mut self, path: &str) -> Result<Module, String> {
        let mut imports = vec![];
        while self.eat("use") {
            let layer = self.ident()?;
            self.expect("::")?;
            let module = format!("{layer}::{}", self.ident()?);
            self.expect("::")?;
            let names = if self.eat("{") {
                self.list("}", Self::ident)?
            } else {
                vec![self.ident()?]
            };
            if names.is_empty() {
                return Err(self.error("at least one import"));
            }
            imports.extend(names.into_iter().map(|name| (module.clone(), name)));
            self.expect(";")?;
        }
        let mut decls = vec![];
        while !self.rest.is_empty() {
            decls.push(self.declaration()?);
        }
        Ok(Module {
            path: path.to_owned(),
            imports,
            decls,
        })
    }
}
