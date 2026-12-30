# cos-idl

Compiles Capability OS `.cos` interface schemas into Rust bindings and
freestanding C11 headers. It is a host tool and does not depend on the OS or
the SDK. The [language specification](docs/idl-spec.md) covers the schema syntax.

```sh
cargo install --path .
```

## Generate bindings for your own interface

A schema lives at `<layer>/<module>.cos`. Yours belongs to the `apps` layer,
for example `idl/apps/echo.cos`:

```
use core::stream::ByteSink;

interface Echo {
    1: attach(out: cap<ByteSink>) -> void;
}
```

Point `--include` at the SDK's schemas so the import resolves. Only the
schemas you name are generated:

```sh
cos-idl --include ../cos-sdk/idl \
    --rust src/generated.rs \
    --c-dir include/cos/gen \
    idl/apps/echo.cos
```

The Rust output refers to `cos_sdk`, so the crate needs that dependency. The C
output includes `<cos/cos_wire.h>` and the headers of any imported module.
Commit the generated files and run the same command with `--check` in CI.
Use `--rust-dir` when several of your modules import one another.

## Compatibility with the ABI

The compiler targets ABI version 1. It carries its own copy of the schema
digest, the inline payload limit and the first facet badge, which must match
`cos-abi` in `cos-sdk`. The golden hashes in both repositories catch a mismatch
in the digest.

## Develop

```sh
cargo test
```
