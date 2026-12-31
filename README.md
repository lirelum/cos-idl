# cos-idl

Compiles Capability OS `.cos` interface schemas into Rust bindings and
freestanding C11 headers. It is a host tool and does not depend on the OS or
the SDK. The [language specification](docs/idl-spec.md) covers the schema syntax.

## Install

This checkout uses Haskell. Install GHC with `base` 4.18 or newer and Cabal,
then run the following commands from this directory.

```sh
cabal build exe:cos-idl
cabal install exe:cos-idl
```

Put Cabal's executable directory on `PATH` or use
`cabal run exe:cos-idl -- --help` to invoke the local build.

The SDK, example and session Makefiles fetch an older Rust revision under
`deps/cos-idl`. Those targets call Cargo directly. Keep their default
`COS_IDL` setting when working with this Haskell checkout.

## Generate bindings for your own interface

A schema lives at `<layer>/<module>.cos`. Yours belongs to the `apps` layer,
for example `idl/apps/echo.cos`:

```
use core::stream::ByteSink;

interface Echo {
    1: attach(out: cap<ByteSink>) -> void;
}
```

Point `--include` at the SDK's schemas so the import resolves. Run this
command from the directory containing `idl/`, alongside `cos-sdk`.
Only explicitly named source modules produce output.

```sh
cos-idl --include ../cos-sdk/idl \
    --rust src/generated.rs \
    --c-dir include/cos/gen \
    idl/apps/echo.cos
```

The Rust output refers to `cos_sdk`, so the crate needs that dependency. The C
output includes `<cos/cos_wire.h>` and the headers of any imported module.
Commit the generated files and run the same command with `--check` in CI.
Use `--rust-dir` and list the related source modules together when one app
module imports another. Import cycles are invalid.

## Compatibility with the ABI

The compiler targets ABI version 1. It carries its own copy of the schema
digest, the inline payload limit and the first facet badge, which must match
`cos-abi` in `cos-sdk`. The golden hashes in both repositories catch a mismatch
in the digest.

## Develop

```sh
cabal test
```
