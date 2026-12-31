# COS IDL Surface Language Specification

This document specifies the lexical syntax, surface grammar, module layout, and static validation rules of the Capability OS Interface Definition Language (`.cos` files such as the SDK's [`idl/`](https://github.com/lirelum/cos-sdk/tree/main/idl)), as implemented by [`cos-idl`](../README.md).

For the canonical hashed wire descriptor format, `SchemaHash` derivation, and IPC message register layout produced from these schemas, see Section 6 of the SDK's [`abi-spec.md`](https://github.com/lirelum/cos-sdk/blob/main/docs/abi-spec.md#6-language-neutral-canonical-descriptors-and-wire-format).

---

## 1. Module Layout and Layering

Every schema file lives at `idl/<layer>/<module>.cos` and has module path `<layer>::<module>`.

- **Valid layers:** `internal`, `core`, `drivers`, `formats`, `apps`.
- **Valid module names:** `[a-z][a-z0-9_]*` (lowercase ASCII, starting with a letter).
- **Allowed cross-layer imports:**
  - Any module may import from another module in the **same layer**.
  - Any module may import from **`core`**.
  - Modules in **`apps`** may also import from **`drivers`** and **`formats`**.
  - All other cross-layer imports (e.g., `core` importing `drivers`, `drivers` importing `apps`, anything importing `internal` outside `internal`) are rejected.
- **Acyclicity:** The module import graph MUST be acyclic.

---

## 2. Lexical Grammar

Source files are UTF-8. Tokens use ASCII. Comments may contain arbitrary UTF-8.

### Whitespace and Comments

- **Whitespace:** The [parser](../src/CosIdl/Parse.hs) accepts Unicode whitespace between tokens.
- **Line comments:** `//` starts a comment that runs to the next `\n` or end of file. Block comments (`/* ... */`) are not part of the language.

### Tokens

| Category | Definition |
|---|---|
| Two-character punctuation | `::` `->` |
| Single-character punctuation | `{` `}` `(` `)` `[` `]` `<` `>` `:` `;` `,` `=` `-` |
| Identifiers | `[A-Za-z_][A-Za-z0-9_]*` (subject to exclusions below) |
| Decimal integers | `[0-9]+` (no signs except `-` before `const` values; no hex/octal/binary prefixes or `_` separators) |

#### Identifier Exclusions

- Identifiers starting with `__` are reserved and rejected by the parser.
- The identifiers `_`, `self`, `Self`, `super`, and `crate` are reserved and rejected by the parser.
- Top-level declaration names MUST NOT shadow built-in type names (`void`, `bool`, `u32`, `i32`, `u64`, `u128`, `SchemaHash`, `bytes`, `cap`).

### Keywords

- **Module / top-level:** `use`, `opaque`, `const`, `enum`, `struct`, `interface`, `object`, `process`, `passive`
- **Block-local:** `facet` (inside `object`), `slot` (inside `process`), `interface` (inside `passive`)

### Built-in Types

- **Scalar / primitive:** `void` (return-only), `bool`, `u32`, `i32`, `u64`, `u128`, `SchemaHash`
- **Variable-length inline byte slice:** `bytes`
- **Capability handles:** `cap` (untyped), `cap<Ident>` (typed capability targeting a declared `interface` or `opaque` type)

---

## 3. Formal Surface Grammar (EBNF)

```ebnf
module         = { import_stmt } { decl } ;

import_stmt    = "use" ident "::" ident "::" ( ident | "{" ident_list "}" ) ";" ;
ident_list     = ident { "," ident } [ "," ] ;

decl           = opaque_decl
               | const_decl
               | enum_decl
               | struct_decl
               | interface_decl
               | object_decl
               | process_decl
               | passive_decl ;

opaque_decl    = "opaque" ident ";" ;

const_decl     = "const" ident ":" type "=" [ "-" ] integer ";" ;

enum_decl      = "enum" ident ":" "u32" "{" [ variant_list ] "}" ;
variant_list   = variant { "," variant } [ "," ] ;
variant        = ident "=" integer ;

struct_decl    = "struct" ident "{" [ field_list ] "}" ;
field_list     = field { "," field } [ "," ] ;
field          = ident ":" type ;

interface_decl = "interface" ident "{" { method } "}" ;
method         = integer ":" ident "(" [ field_list ] ")" "->" type ";" ;

object_decl    = "object" ident "{" { facet_decl } "}" ;
facet_decl     = "facet" ident ":" ident [ "[" integer "]" ] ";" ;

process_decl   = "process" ident "{" { slot_decl } "}" ;
slot_decl      = "slot" integer ident ":" "cap" "<" ident ">" ";" ;

passive_decl   = "passive" ident "{" "interface" ident ";" "}" ;

type           = "void"
               | "bool"
               | "u32"
               | "i32"
               | "u64"
               | "u128"
               | "SchemaHash"
               | "bytes"
               | "cap" [ "<" ident ">" ]
               | ident ;

ident          = ( "A".."Z" | "a".."z" | "_" ) { "A".."Z" | "a".."z" | "0".."9" | "_" } ;
integer        = "0".."9" { "0".."9" } ;
```

Notes:
- Comma-separated lists (`ident_list`, `variant_list`, `field_list`) accept an optional trailing comma.
- Semicolon-terminated items inside `interface`, `object`, `process`, and `passive` require a `;` after every item.

---

## 4. Static Semantics and Validation Rules

Before code generation, `cos-idl` validates the entire schema graph:

### Name Resolution and Uniqueness

- **Global uniqueness:** All top-level declaration names across all modules MUST be unique after `snake_case` normalization (so `ByteSink` and `byte_sink` collide globally).
- **Local visibility:** A module may reference declarations defined in itself or explicitly imported via `use` statements. Imports within a module MUST be unique after `snake_case` normalization and MUST resolve to an existing declaration in the target module.
- **Member uniqueness:** Within each declaration, member names (enum variants, struct fields, interface methods, method parameters, object facets, process slots) MUST be unique after `snake_case` normalization.

### Declaration Constraints

1. **`opaque Name;`**
   - Declares an opaque capability target usable in `cap<Name>` (for example `opaque Code;`). Cannot be used as a value type.
2. **`const NAME: Type = Value;`**
   - `Type` MUST be `i32`, `u32`, or `u64`, and `Value` MUST fit in the declared integer range.
3. **`enum Name : u32 { ... }`**
   - MUST contain at least one variant.
   - Underlying representation is always `u32`.
   - Variant discriminants MUST fit in `u32` and be unique within the enum.
4. **`struct Name { ... }`**
   - MUST contain at least one field.
   - Field types MUST be fixed-size value types (`bool`, `u32`, `i32`, `u64`, `u128`, `SchemaHash`, or another `struct` / `enum`). `void`, `bytes`, and `cap` / `cap<T>` are forbidden in struct fields.
   - Structs MUST NOT be recursive (directly or mutually).
   - Total packed wire width MUST NOT exceed `MAX_INLINE_PAYLOAD` (`896` bytes).
5. **`interface Name { ... }`**
   - MUST contain at least one method.
   - Method ordinals MUST be positive (`>= 1`) `u32` integers and unique within the interface. Ordinals are sorted ascending when forming the canonical descriptor.
   - `void` is permitted only as a return type, never as a parameter type.
   - Each method may accept **at most one** capability parameter (`cap` or `cap<T>`).
   - Any method returning `bytes` MUST declare a parameter named `max_len` of type `u32`.
   - The minimum inline request payload width (summing fixed field sizes plus 4 bytes per `bytes` parameter) MUST NOT exceed `MAX_INLINE_PAYLOAD` (`896` bytes).
6. **`object Name { ... }`**
   - MUST declare at least one `facet`.
   - Each facet MUST reference a visible `interface`, and each interface may appear at most once per `object`.
   - Optional role count `[N]` defaults to `1` and MUST be `>= 1` (`u32`).
   - Facet badges are assigned sequentially starting at `OWNER_FACET_BADGE + 1` (`2`), advancing by `N` per facet.
   - A facet automatically receives `grant = true` if any method on its interface takes a capability parameter.
7. **`process Name { ... }`**
   - MUST declare at least one `slot`.
   - Slot indices MUST be unique `u32` values.
   - Each slot type MUST be `cap<Interface>` referencing a visible `interface`.
8. **`passive Name { interface Iface; }`**
   - MUST reference a visible `interface`.

---

## 5. Editor Support

A zero-dependency VS Code syntax highlighting extension for `.cos` files lives in [`vscode-cos-idl`](https://github.com/lirelum/vscode-cos-idl/blob/main/README.md).
