//! Freestanding C11 bindings. Wire codecs operate on individual fields, so
//! padding and alignment of native C structs never affect the protocol.

use crate::{model::*, snake};
use std::{collections::BTreeSet, fmt::Write};

fn upper(name: &str) -> String {
    snake(name).to_ascii_uppercase()
}

// Fields and operation names are the only unprefixed user identifiers in C.
// Escape the prefix itself, too, to keep this mapping one-to-one.
fn member(name: &str) -> String {
    const RESERVED: &str = "auto break case char const continue default do double else enum extern
        float for goto if inline int long register restrict return short signed sizeof static struct
        switch typedef union unsigned void volatile while bool true false NULL";
    if name.starts_with('_')
        || name.starts_with("cos_")
        || RESERVED.split_whitespace().any(|s| s == name)
    {
        format!("cos_{name}")
    } else {
        name.to_owned()
    }
}

fn c_type(ty: &Type) -> String {
    match ty {
        Type::Bool => "bool",
        Type::U32 => "uint32_t",
        Type::I32 => "int32_t",
        Type::U64 => "uint64_t",
        Type::U128 => "cos_u128_t",
        Type::SchemaHash => "cos_schema_hash_t",
        Type::Cap(_) => "cos_cap_t",
        Type::Named(name) => return format!("cos_{}_t", snake(name)),
        Type::Void | Type::Bytes => unreachable!("not a value type"),
    }
    .into()
}

fn codec(ty: &Type) -> String {
    match ty {
        Type::Bool => "bool",
        Type::U32 => "u32",
        Type::I32 => "i32",
        Type::U64 => "u64",
        Type::U128 | Type::SchemaHash => "u128",
        Type::Named(name) => return snake(name),
        _ => unreachable!("not a fixed-size value"),
    }
    .into()
}

fn emit_enum(out: &mut String, name: &str, variants: &[(String, u32)]) {
    let n = snake(name);
    let prefix = upper(name);
    writeln!(out, "\ntypedef uint32_t cos_{n}_t;").unwrap();
    for (variant, id) in variants {
        writeln!(
            out,
            "#define COS_{prefix}_{} UINT32_C({id})",
            upper(variant)
        )
        .unwrap();
    }
    writeln!(
        out,
        "static inline bool cos_{n}_valid(cos_{n}_t v) {{\n    switch (v) {{"
    )
    .unwrap();
    for (variant, _) in variants {
        writeln!(out, "    case COS_{prefix}_{}:", upper(variant)).unwrap();
    }
    writeln!(
        out,
        "        return true;
    default: return false;
    }}
}}
static inline cos_ipc_error_t cos_read_{n}(cos_wire_reader_t *r, cos_{n}_t *v) {{
    COS_TRY(cos_read_u32(r, v));
    return cos_{n}_valid(*v) ? COS_OK : COS_INVALID_ARG;
}}
static inline cos_ipc_error_t cos_write_{n}(cos_wire_writer_t *w, cos_{n}_t v) {{
    return cos_{n}_valid(v) ? cos_write_u32(w, v) : COS_INVALID_ARG;
}}"
    )
    .unwrap();
}

fn emit_struct(out: &mut String, name: &str, fields: &[Field]) {
    let n = snake(name);
    out.push_str("\ntypedef struct {\n");
    for f in fields {
        writeln!(out, "    {} {};", c_type(&f.ty), member(&f.name)).unwrap();
    }
    writeln!(out, "}} cos_{n}_t;").unwrap();
    writeln!(
        out,
        "static inline cos_ipc_error_t cos_read_{n}(cos_wire_reader_t *r, cos_{n}_t *v) {{"
    )
    .unwrap();
    for f in fields {
        writeln!(
            out,
            "    COS_TRY(cos_read_{}(r, &v->{}));",
            codec(&f.ty),
            member(&f.name)
        )
        .unwrap();
    }
    out.push_str("    return COS_OK;\n}\n");
    writeln!(
        out,
        "static inline cos_ipc_error_t cos_write_{n}(cos_wire_writer_t *w, cos_{n}_t v) {{"
    )
    .unwrap();
    for f in fields {
        writeln!(
            out,
            "    COS_TRY(cos_write_{}(w, v.{}));",
            codec(&f.ty),
            member(&f.name)
        )
        .unwrap();
    }
    out.push_str("    return COS_OK;\n}\n");
}

// Emit local dependencies first, regardless of declaration order.
fn emit_value(out: &mut String, module: &Module, d: &Decl, done: &mut BTreeSet<String>) {
    if !done.insert(d.name.clone()) {
        return;
    }
    match &d.kind {
        Kind::Enum(variants) => emit_enum(out, &d.name, variants),
        Kind::Struct(fields) => {
            for field in fields {
                if let Type::Named(name) = &field.ty
                    && let Some(dep) = module.decls.iter().find(|dep| dep.name == *name)
                {
                    emit_value(out, module, dep, done);
                }
            }
            emit_struct(out, &d.name, fields);
        }
        _ => {}
    }
}

// The explicit max_len parameter is derived from the output buffer, both
// for callers and server handlers. It stays in position in the wire frame.
fn is_bound(m: &Method, f: &Field) -> bool {
    m.ret == Type::Bytes && f.name == "max_len"
}

fn signature(m: &Method) -> String {
    let mut s = String::new();
    for f in &m.params {
        let name = &f.name;
        if is_bound(m, f) {
            continue;
        }
        if f.ty == Type::Bytes {
            write!(s, ", const uint8_t *arg_{name}, uint32_t len_{name}").unwrap();
        } else {
            write!(s, ", {} arg_{name}", c_type(&f.ty)).unwrap();
        }
    }
    match &m.ret {
        Type::Void => {}
        Type::Bytes => s.push_str(", uint8_t *out, uint32_t out_cap, uint32_t *out_len"),
        ty => write!(s, ", {} *out", c_type(ty)).unwrap(),
    }
    s
}

fn emit_client(out: &mut String, name: &str, m: &Method) {
    let prefix = upper(name);
    let method = &m.name;
    let method_id = upper(method);
    writeln!(
        out,
        "\nstatic inline cos_ipc_error_t cos_{}_{method}(cos_cap_t target{}) {{",
        snake(name),
        signature(m)
    )
    .unwrap();
    match m.ret {
        Type::Void => {}
        Type::Bytes => {
            out.push_str("    if (!out_len || (out_cap && !out)) return COS_INVALID_ARG;\n")
        }
        _ => out.push_str("    if (!out) return COS_INVALID_ARG;\n"),
    }
    if m.params.iter().all(|p| matches!(p.ty, Type::Cap(_))) {
        out.push_str("    cos_wire_writer_t w = {0};\n");
    } else {
        out.push_str("    uint8_t req[COS_MAX_INLINE_PAYLOAD];\n    cos_wire_writer_t w = {req, sizeof req, 0};\n");
    }
    out.push_str("    uint8_t reply[COS_MAX_INLINE_PAYLOAD];\n    cos_wire_reader_t r;\n");
    let mut cap = "COS_CAP_NONE".to_string();
    for f in &m.params {
        let p = &f.name;
        match &f.ty {
            Type::Cap(_) => cap = format!("arg_{p}"),
            Type::Bytes => {
                writeln!(out, "    COS_TRY(cos_write_bytes(&w, arg_{p}, len_{p}));").unwrap()
            }
            _ if is_bound(m, f) => {
                out.push_str("    COS_TRY(cos_write_u32(&w, cos_bytes_limit(out_cap)));\n")
            }
            ty => writeln!(out, "    COS_TRY(cos_write_{}(&w, arg_{p}));", codec(ty)).unwrap(),
        }
    }
    let out_cap = if matches!(m.ret, Type::Cap(_)) {
        "out"
    } else {
        "NULL"
    };
    writeln!(
        out,
        "    COS_TRY(cos_invoke(target, COS_{prefix}_SCHEMA, COS_{prefix}_METHOD_{method_id},
                       &w, {cap}, reply, &r, {out_cap}));"
    )
    .unwrap();
    match &m.ret {
        Type::Bytes => out.push_str("    return cos_read_output(&r, out, out_cap, out_len);\n"),
        Type::Void | Type::Cap(_) => {
            out.push_str("    return r.remaining ? COS_INVALID_ARG : COS_OK;\n")
        }
        ty => writeln!(
            out,
            "    {} value;
    COS_TRY(cos_read_{}(&r, &value));
    if (r.remaining) return COS_INVALID_ARG;
    *out = value;
    return COS_OK;",
            c_type(ty),
            codec(ty)
        )
        .unwrap(),
    }
    out.push_str("}\n");
}

fn emit_case(out: &mut String, name: &str, m: &Method) {
    let method = member(&m.name);
    writeln!(
        out,
        "    case COS_{}_METHOD_{}: {{",
        upper(name),
        upper(&m.name)
    )
    .unwrap();
    if !m.params.iter().any(|p| matches!(p.ty, Type::Cap(_))) {
        out.push_str("        if (call->recv_cap) return COS_INVALID_ARG;\n");
    }
    let mut args = "call".to_string();
    for f in &m.params {
        let p = &f.name;
        match &f.ty {
            Type::Cap(_) => args.push_str(", call->recv_cap"),
            Type::Bytes => {
                writeln!(
                    out,
                    "        const uint8_t *arg_{p};
        uint32_t len_{p};
        COS_TRY(cos_read_bytes(&call->request, &arg_{p}, &len_{p}));"
                )
                .unwrap();
                write!(args, ", arg_{p}, len_{p}").unwrap();
            }
            ty => {
                writeln!(
                    out,
                    "        {} arg_{p};
        COS_TRY(cos_read_{}(&call->request, &arg_{p}));",
                    c_type(ty),
                    codec(ty)
                )
                .unwrap();
                if !is_bound(m, f) {
                    write!(args, ", arg_{p}").unwrap();
                }
            }
        }
    }
    writeln!(
        out,
        "        if (call->request.remaining) return COS_INVALID_ARG;
        if (!ops->{method}) return COS_UNKNOWN_METHOD;"
    )
    .unwrap();
    match &m.ret {
        Type::Bytes => writeln!(
            out,
            "        if (call->reply.capacity < 4) return COS_BUFFER_TOO_SMALL;
        uint32_t limit = cos_bytes_limit(arg_max_len), len = 0;
        if (limit > call->reply.capacity - 4) limit = call->reply.capacity - 4;
        COS_TRY(ops->{method}({args}, call->reply.data + 4, limit, &len));
        if (len > limit) return COS_BUFFER_TOO_SMALL;
        COS_TRY(cos_write_u32(&call->reply, len));
        call->reply.len += len;
        return COS_OK;"
        )
        .unwrap(),
        Type::Void => writeln!(out, "        return ops->{method}({args});").unwrap(),
        Type::Cap(_) => writeln!(
            out,
            "        cos_cap_t cap = COS_CAP_NONE;
        COS_TRY(ops->{method}({args}, &cap));
        if (!cap) return COS_INVALID_ARG;
        call->reply_cap = cap;
        return COS_OK;"
        )
        .unwrap(),
        ty => writeln!(
            out,
            "        {} value = {{0}};
        COS_TRY(ops->{method}({args}, &value));
        return cos_write_{}(&call->reply, value);",
            c_type(ty),
            codec(ty)
        )
        .unwrap(),
    }
    out.push_str("    }\n");
}

fn emit_interface(out: &mut String, name: &str, methods: &[Method], hash: u128) {
    let n = snake(name);
    let prefix = upper(name);
    writeln!(out, "\n#define COS_{prefix}_SCHEMA_LO UINT64_C(0x{:016x})
#define COS_{prefix}_SCHEMA_HI UINT64_C(0x{:016x})
#define COS_{prefix}_SCHEMA ((cos_schema_hash_t){{COS_{prefix}_SCHEMA_LO, COS_{prefix}_SCHEMA_HI}})", hash as u64, hash >> 64).unwrap();
    for m in methods {
        writeln!(
            out,
            "#define COS_{prefix}_METHOD_{} UINT32_C({})",
            upper(&m.name),
            m.ordinal
        )
        .unwrap();
    }
    for m in methods {
        emit_client(out, name, m);
    }
    out.push_str("\ntypedef struct {\n");
    for m in methods {
        writeln!(
            out,
            "    cos_ipc_error_t (*{})(cos_server_call_t *call{});",
            member(&m.name),
            signature(m)
        )
        .unwrap();
    }
    writeln!(
        out,
        "}} cos_{n}_ops_t;

static inline cos_ipc_error_t cos_{n}_dispatch(const void *table, cos_server_call_t *call) {{
    const cos_{n}_ops_t *ops = table;
    if (!ops) return COS_UNKNOWN_METHOD;
    if (call->request.remaining > COS_MAX_INLINE_PAYLOAD) return COS_INVALID_ARG;
    switch (call->method) {{"
    )
    .unwrap();
    for m in methods {
        emit_case(out, name, m);
    }
    out.push_str("    default: return COS_UNKNOWN_METHOD;\n    }\n}\n");
}

fn emit_object(out: &mut String, name: &str, facets: &[Facet]) {
    write!(
        out,
        "\nstatic inline _Noreturn void cos_{}_serve(void *state",
        snake(name)
    )
    .unwrap();
    for f in facets {
        write!(
            out,
            ",\n    const cos_{}_ops_t *ops_{}",
            snake(&f.interface),
            f.name
        )
        .unwrap();
    }
    out.push_str(") {\n    const cos_facet_t facets[] = {\n");
    for f in facets {
        writeln!(
            out,
            "        {{COS_{}_SCHEMA, UINT64_C({}), UINT32_C({}), {}, ops_{}, cos_{}_dispatch}},",
            upper(&f.interface),
            f.badge,
            f.roles,
            f.grant,
            f.name,
            snake(&f.interface)
        )
        .unwrap();
    }
    out.push_str(
        "    };\n    cos_object_serve(state, facets, sizeof facets / sizeof facets[0]);\n}\n",
    );
}

pub fn emit(schema: &Schema, module: &Module) -> Result<String, String> {
    let guard = format!(
        "COS_GEN_{}_H",
        module.path.replace("::", "_").to_ascii_uppercase()
    );
    let mut out = format!(
        "/* Generated by cos-idl from {}. Do not edit. */\n#ifndef {guard}\n#define {guard}\n\n#include <cos/cos_wire.h>\n",
        module.path
    );
    if module
        .decls
        .iter()
        .any(|d| matches!(d.kind, Kind::Object(_)))
    {
        out.push_str("#include <cos/cos_rt.h>\n");
    }
    for path in module
        .imports
        .iter()
        .map(|(path, _)| path)
        .collect::<BTreeSet<_>>()
    {
        writeln!(out, "#include <cos/gen/{}.h>", path.replace("::", "_")).unwrap();
    }
    let mut done = BTreeSet::new();
    for d in &module.decls {
        emit_value(&mut out, module, d, &mut done);
    }
    for d in &module.decls {
        let name = &d.name;
        let prefix = upper(name);
        match &d.kind {
            Kind::Interface(methods) => emit_interface(&mut out, name, methods, schema.hash(name)),
            Kind::Const(ty, value) => {
                let lit = match ty {
                    Type::U32 => format!("UINT32_C({value})"),
                    Type::I32 => format!("((int32_t)({value}))"),
                    Type::U64 => format!("UINT64_C({value})"),
                    _ => return Err(format!("{}: unsupported C constant type", d.location)),
                };
                writeln!(out, "\n#define COS_{prefix} {lit}").unwrap();
            }
            Kind::Opaque => {
                writeln!(out, "\ntypedef cos_cap_t cos_{}_cap_t;", snake(name)).unwrap()
            }
            _ => {}
        }
    }
    for d in &module.decls {
        let prefix = upper(&d.name);
        match &d.kind {
            Kind::Object(facets) => emit_object(&mut out, &d.name, facets),
            Kind::Process(slots) => {
                for slot in slots {
                    let s = upper(&slot.name);
                    writeln!(
                        out,
                        "\n#define COS_{prefix}_SLOT_{s} UINT32_C({})
#define COS_{prefix}_SLOT_{s}_SCHEMA COS_{}_SCHEMA",
                        slot.index,
                        upper(&slot.interface)
                    )
                    .unwrap();
                }
            }
            Kind::Passive(iface) => writeln!(
                out,
                "\n#define COS_{prefix}_SCHEMA COS_{}_SCHEMA",
                upper(iface)
            )
            .unwrap(),
            _ => {}
        }
    }
    writeln!(out, "\n#endif /* {guard} */").unwrap();
    Ok(out)
}
