//! Resolved declarations shared by both binding generators.

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Type {
    Void,
    Bool,
    U32,
    I32,
    U64,
    U128,
    SchemaHash,
    Bytes,
    Cap(Option<String>),
    Named(String),
}

#[derive(Debug)]
pub struct Field {
    pub name: String,
    pub ty: Type,
}

#[derive(Debug)]
pub struct Method {
    pub ordinal: u32,
    pub name: String,
    pub params: Vec<Field>,
    pub ret: Type,
}

#[derive(Debug)]
pub struct Facet {
    pub name: String,
    pub interface: String,
    pub roles: u32,
    pub badge: u64,
    pub grant: bool,
}

#[derive(Debug)]
pub struct Slot {
    pub index: u32,
    pub name: String,
    pub interface: String,
}

#[derive(Debug)]
pub enum Kind {
    Const(Type, i128),
    Opaque,
    Enum(Vec<(String, u32)>),
    Struct(Vec<Field>),
    Interface(Vec<Method>),
    Object(Vec<Facet>),
    Process(Vec<Slot>),
    Passive(String),
}

#[derive(Debug)]
pub struct Decl {
    pub name: String,
    pub kind: Kind,
    pub location: String,
}

#[derive(Debug)]
pub struct Module {
    pub path: String,
    pub imports: Vec<(String, String)>,
    pub decls: Vec<Decl>,
}

#[derive(Debug)]
pub struct Schema {
    pub modules: Vec<Module>,
}
