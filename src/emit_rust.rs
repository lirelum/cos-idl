//! Generate freestanding clients and dispatchers against the public SDK.

use proc_macro2::{Ident, Span, TokenStream};
use quote::{format_ident, quote};

use crate::{model::*, snake};

pub fn emit(schema: &Schema, module: &Module) -> Result<String, String> {
    let mut items = TokenStream::new();
    for decl in &module.decls {
        let name = ident(&decl.name);
        let prefix = snake(&decl.name).to_uppercase();
        items.extend(match &decl.kind {
            Kind::Const(ty, n) => {
                let ty = rust_type(module, ty);
                let literal: TokenStream = n.to_string().parse().unwrap();
                quote!(pub const #name: #ty = #literal;)
            }
            Kind::Opaque => {
                let token = format_ident!("{}Token", name);
                quote! {
                    #[derive(Clone, Copy, Debug)]
                    pub struct #token(::cos_sdk::CapHandle);
                    impl #token {
                        pub const fn from_cap(cap: ::cos_sdk::CapHandle) -> Self { Self(cap) }
                        pub const fn cap(&self) -> ::cos_sdk::CapHandle { self.0 }
                    }
                    impl ::cos_sdk::TypedClient for #token {
                        const SCHEMA_HASH: ::cos_sdk::SchemaHash = ::cos_sdk::SchemaHash::ZERO;
                        fn from_raw_cap(cap: ::cos_sdk::CapHandle) -> Self { Self(cap) }
                        fn raw_cap(&self) -> ::cos_sdk::CapHandle { self.0 }
                    }
                }
            }
            Kind::Enum(variants) => {
                let names: Vec<_> = variants.iter().map(|(v, _)| ident(v)).collect();
                let tags: Vec<_> = variants.iter().map(|(_, tag)| tag).collect();
                quote! {
                    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
                    #[repr(u32)]
                    pub enum #name { #(#names = #tags,)* }
                    impl #name {
                        pub fn encode(&self, w: &mut ::cos_sdk::WireWriter<'_>) -> Result<(), ::cos_sdk::IpcError> {
                            w.write_u32(*self as u32)
                        }

                        pub fn decode(r: &mut ::cos_sdk::WireReader<'_>) -> Result<Self, ::cos_sdk::IpcError> {
                            match r.read_u32()? {
                                #(#tags => Ok(Self::#names),)*
                                _ => Err(::cos_sdk::IpcError::InvalidArg),
                            }
                        }
                    }
                }
            }
            Kind::Struct(fields) => {
                let names: Vec<_> = fields.iter().map(|f| ident(&f.name)).collect();
                let types = fields.iter().map(|f| rust_type(module, &f.ty));
                let writes = fields.iter().zip(&names).map(|(f, n)| write(&f.ty, quote!(self.#n)));
                let reads = fields.iter().map(|f| read(module, &f.ty));
                quote! {
                    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
                    pub struct #name { #(pub #names: #types,)* }
                    impl #name {
                        pub fn encode(&self, __w: &mut ::cos_sdk::WireWriter<'_>) -> Result<(), ::cos_sdk::IpcError> {
                            #(#writes)*
                            Ok(())
                        }

                        pub fn decode(__r: &mut ::cos_sdk::WireReader<'_>) -> Result<Self, ::cos_sdk::IpcError> {
                            Ok(Self { #(#names: #reads?,)* })
                        }
                    }
                }
            }
            Kind::Interface(methods) => interface(module, &decl.name, schema.hash(&decl.name), methods),
            Kind::Object(facets) => object(module, &decl.name, facets),
            Kind::Process(slots) => {
                let constants = slots.iter().map(|slot| {
                    let slot_name = format_ident!("{}_SLOT_{}", prefix, slot.name.to_uppercase());
                    let hash = format_ident!("{}_SCHEMA_HASH", slot_name);
                    let schema = hash_ref(module, &slot.interface);
                    let index = slot.index;
                    quote! {
                        pub const #slot_name: u32 = #index;
                        pub const #hash: ::cos_sdk::SchemaHash = #schema;
                    }
                });
                quote!(#(#constants)*)
            }
            Kind::Passive(iface) => {
                let hash = format_ident!("{}_SCHEMA_HASH", prefix);
                let schema = hash_ref(module, iface);
                quote!(pub const #hash: ::cos_sdk::SchemaHash = #schema;)
            }
        });
    }
    let ast =
        syn::parse2(items).map_err(|e| format!("{}: invalid Rust bindings: {e}", module.path))?;
    Ok(prettyplease::unparse(&ast))
}

fn ident(name: &str) -> Ident {
    syn::parse_str(name).unwrap_or_else(|_| Ident::new_raw(name, Span::call_site()))
}

// SDK modules are siblings. App and substrate-private crates use the SDK's exports.
fn path(module: &Module, name: &str) -> TokenStream {
    let Some((source, _)) = module.imports.iter().find(|(_, item)| item == name) else {
        return quote!();
    };
    let in_sdk = |path: &str| !path.starts_with("apps::") && !path.starts_with("internal::");
    if !in_sdk(&module.path) && in_sdk(source) {
        quote!(::cos_sdk::)
    } else {
        let sibling = ident(&source.replace("::", "_"));
        quote!(super::#sibling::)
    }
}

fn hash_ref(module: &Module, name: &str) -> TokenStream {
    let path = path(module, name);
    let hash = format_ident!("{}_SCHEMA_HASH", snake(name).to_uppercase());
    quote!(#path #hash)
}

fn rust_type(module: &Module, ty: &Type) -> TokenStream {
    match ty {
        Type::Void => quote!(()),
        Type::Bool => quote!(bool),
        Type::U32 => quote!(u32),
        Type::I32 => quote!(i32),
        Type::U64 => quote!(u64),
        Type::U128 => quote!(u128),
        Type::SchemaHash => quote!(::cos_sdk::SchemaHash),
        Type::Bytes => quote!(&[u8]),
        Type::Cap(_) => quote!(::cos_sdk::CapHandle),
        Type::Named(name) => {
            let path = path(module, name);
            let name = ident(name);
            quote!(#path #name)
        }
    }
}

// Values use their generated codecs. Capabilities travel out of band.
fn codec(ty: &Type) -> &'static str {
    match ty {
        Type::Bool => "bool",
        Type::U32 => "u32",
        Type::I32 => "i32",
        Type::U64 => "u64",
        Type::U128 => "u128",
        Type::SchemaHash => "schema_hash",
        Type::Bytes => "slice",
        _ => unreachable!("expected a wire primitive"),
    }
}

fn write(ty: &Type, val: TokenStream) -> TokenStream {
    if matches!(ty, Type::Named(_)) {
        quote!(#val.encode(__w)?;)
    } else {
        let write = format_ident!("write_{}", codec(ty));
        quote!(__w.#write(#val)?;)
    }
}

fn read(module: &Module, ty: &Type) -> TokenStream {
    if matches!(ty, Type::Named(_)) {
        let name = rust_type(module, ty);
        quote!(#name::decode(__r))
    } else {
        let read = format_ident!("read_{}", codec(ty));
        quote!(__r.#read())
    }
}

fn interface(module: &Module, name: &str, digest: u128, methods: &[Method]) -> TokenStream {
    let iface = ident(name);
    let client = format_ident!("{}Client", name);
    let dispatch = format_ident!("dispatch_{}", snake(name));
    let prefix = snake(name).to_uppercase();
    let hash = format_ident!("{}_SCHEMA_HASH", prefix);
    let digest: syn::LitInt = syn::parse_str(&format!("0x{digest:032x}")).unwrap();

    let mut constants = TokenStream::new();
    let mut signatures = TokenStream::new();
    let mut calls = TokenStream::new();
    let mut arms = TokenStream::new();
    for m in methods {
        let ordinal = format_ident!("{}_METHOD_{}", prefix, m.name.to_uppercase());
        let id = m.ordinal;
        constants.extend(quote!(pub const #ordinal: ::cos_sdk::MethodId = #id;));
        let sig = signature(module, m);
        signatures.extend(quote!(#sig;));
        let body = call(module, m, &hash, &ordinal);
        calls.extend(quote!(pub #sig { #body }));
        let arm = dispatch_arm(module, m);
        arms.extend(quote!(#ordinal => { #arm }));
    }

    quote! {
        pub trait #iface { #signatures }

        pub const #hash: ::cos_sdk::SchemaHash = ::cos_sdk::SchemaHash(#digest);
        #constants

        pub struct #client<T: ::cos_sdk::Transport = ::cos_sdk::ShimTransport> {
            cap: ::cos_sdk::CapHandle,
            transport: T,
        }

        impl #client {
            pub const SCHEMA_HASH: ::cos_sdk::SchemaHash = #hash;

            pub const fn from_cap(cap: ::cos_sdk::CapHandle) -> Self {
                Self::with_transport(cap, ::cos_sdk::ShimTransport)
            }
        }

        impl ::cos_sdk::TypedClient for #client {
            const SCHEMA_HASH: ::cos_sdk::SchemaHash = #hash;
            fn from_raw_cap(cap: ::cos_sdk::CapHandle) -> Self { Self::from_cap(cap) }
            fn raw_cap(&self) -> ::cos_sdk::CapHandle { self.cap }
        }

        impl<T: ::cos_sdk::Transport> #client<T> {
            pub const fn with_transport(cap: ::cos_sdk::CapHandle, transport: T) -> Self {
                Self { cap, transport }
            }

            pub const fn cap(&self) -> ::cos_sdk::CapHandle { self.cap }
            pub const fn transport(&self) -> &T { &self.transport }
            #calls
        }

        pub fn #dispatch(
            __server: &mut impl #iface,
            __method: ::cos_sdk::MethodId,
            __request: &[u8],
            __recv_cap: ::cos_sdk::CapHandle,
            __reply: &mut [u8],
        ) -> Result<(usize, ::cos_sdk::CapHandle), ::cos_sdk::IpcError> {
            if __request.len() > ::cos_sdk::MAX_INLINE_PAYLOAD {
                return Err(::cos_sdk::IpcError::InvalidArg);
            }
            let __r = &mut ::cos_sdk::WireReader::new(__request);
            match __method {
                #arms
                _ => Err(::cos_sdk::IpcError::UnknownMethod),
            }
        }
    }
}

// In both trait and client methods the bounded output slice replaces max_len.
fn signature(module: &Module, method: &Method) -> TokenStream {
    let name = ident(&method.name);
    let params = method.params.iter().map(|p| {
        if method.ret == Type::Bytes && p.name == "max_len" {
            quote!(__out: &mut [u8])
        } else {
            let name = ident(&p.name);
            let ty = rust_type(module, &p.ty);
            quote!(#name: #ty)
        }
    });
    let ret = if method.ret == Type::Bytes {
        quote!(u32)
    } else {
        rust_type(module, &method.ret)
    };
    quote!(fn #name(&mut self, #(#params),*) -> Result<#ret, ::cos_sdk::IpcError>)
}

fn call(module: &Module, method: &Method, hash: &Ident, ordinal: &Ident) -> TokenStream {
    let mut writes = TokenStream::new();
    let mut send_cap = quote!(::cos_sdk::CAP_NONE);
    let mut bound = TokenStream::new();
    for p in &method.params {
        let name = ident(&p.name);
        if matches!(p.ty, Type::Cap(_)) {
            send_cap = quote!(#name);
        } else if method.ret == Type::Bytes && p.name == "max_len" {
            bound = quote!(let __max = __out.len().min(::cos_sdk::MAX_INLINE_PAYLOAD - 4););
            writes.extend(quote!(__w.write_u32(__max as u32)?;));
        } else {
            writes.extend(write(&p.ty, quote!(#name)));
        }
    }

    let bad_cap = if matches!(method.ret, Type::Cap(_)) {
        quote!(__cap == ::cos_sdk::CAP_NONE)
    } else {
        quote!(__cap != ::cos_sdk::CAP_NONE)
    };
    let result = match &method.ret {
        Type::Void => quote!(Ok(())),
        Type::Cap(_) => quote!(Ok(__cap)),
        Type::Bytes => quote! {
            let __data = __r.read_slice()?;
            if __r.remaining() != 0 || __data.len() > __max {
                return Err(::cos_sdk::IpcError::InvalidArg);
            }
            __out[..__data.len()].copy_from_slice(__data);
            Ok(__data.len() as u32)
        },
        ty => read(module, ty),
    };

    quote! {
        #bound
        ::cos_sdk::idl::call(
            &mut self.transport, self.cap, #hash, #ordinal, #send_cap,
            |__w| {
                #writes
                Ok(())
            },
            |__r, __cap| {
                if #bad_cap {
                    return Err(::cos_sdk::IpcError::InvalidArg);
                }
                #result
            },
        )
    }
}

fn dispatch_arm(module: &Module, method: &Method) -> TokenStream {
    let name = ident(&method.name);
    let mut reads = TokenStream::new();
    let mut args = Vec::new();
    let mut cap_check = quote! {
        if __recv_cap != ::cos_sdk::CAP_NONE {
            return Err(::cos_sdk::IpcError::InvalidArg);
        }
    };
    for p in &method.params {
        let name = ident(&p.name);
        if matches!(p.ty, Type::Cap(_)) {
            // An absent incoming capability can represent empty passive data.
            cap_check = quote!();
            args.push(quote!(__recv_cap));
        } else if method.ret == Type::Bytes && p.name == "max_len" {
            reads.extend(quote!(let __max = __r.read_u32()?;));
            args.push(quote!(__out));
        } else {
            let value = read(module, &p.ty);
            reads.extend(quote!(let #name = #value?;));
            args.push(quote!(#name));
        }
    }

    let invoke = quote!(__server.#name(#(#args),*));
    let encode = match &method.ret {
        Type::Void => quote! { #invoke?; Ok((0, ::cos_sdk::CAP_NONE)) },
        Type::Cap(_) => quote!(Ok((0, #invoke?))),
        Type::Bytes => quote!(::cos_sdk::idl::reply_bytes(__reply, __max, |__out| #invoke)),
        ty => {
            let encode = write(ty, quote!(__value));
            quote! {
                let __value = #invoke?;
                let __w = &mut ::cos_sdk::WireWriter::new(__reply);
                #encode
                Ok((__w.len(), ::cos_sdk::CAP_NONE))
            }
        }
    };

    quote! {
        #cap_check
        #reads
        if __r.remaining() != 0 {
            return Err(::cos_sdk::IpcError::InvalidArg);
        }
        #encode
    }
}

fn object(module: &Module, name: &str, facets: &[Facet]) -> TokenStream {
    let prefix = snake(name).to_uppercase();
    let interfaces = format_ident!("{}_INTERFACES", prefix);
    let dispatch = format_ident!("dispatch_{}", snake(name));
    let mut entries = TokenStream::new();
    let mut helpers = TokenStream::new();
    let mut arms = TokenStream::new();
    let mut traits = Vec::new();
    for f in facets {
        let path = path(module, &f.interface);
        let iface = ident(&f.interface);
        traits.push(quote!(#path #iface));
        let hash = hash_ref(module, &f.interface);
        let client = format_ident!("{}Client", f.interface);
        let roles = u64::from(f.roles);
        let grant = f.grant;
        let badge = f.badge;
        let end = badge + roles;
        let first = format_ident!("{}_{}_BADGE", prefix, f.name.to_uppercase());
        let open = format_ident!("open_{}_{}", snake(name), f.name);
        let handle = format_ident!("dispatch_{}", snake(&f.interface));
        entries.extend(
            quote!(::cos_sdk::InterfaceDesc { schema: #hash, roles: #roles, grant: #grant },),
        );
        helpers.extend(quote! {
            pub const #first: ::cos_sdk::Badge = #badge;
            pub fn #open(
                owner: &mut ::cos_sdk::OwnerFacetClient<impl ::cos_sdk::Transport>,
                role: u64,
            ) -> Result<#path #client, ::cos_sdk::IpcError> {
                if role >= #roles {
                    return Err(::cos_sdk::IpcError::InvalidArg);
                }
                owner.mint_facet(#hash, role).map(#path #client::from_cap)
            }
        });
        arms.extend(quote! {
            #first..#end if schema == #hash => #path #handle(server, method, request, recv_cap, reply),
        });
    }

    quote! {
        pub const #interfaces: &[::cos_sdk::InterfaceDesc] = &[#entries];
        #helpers

        pub fn #dispatch<S: #(#traits)+*>(
            server: &mut S,
            badge: ::cos_sdk::Badge,
            schema: ::cos_sdk::SchemaHash,
            method: ::cos_sdk::MethodId,
            request: &[u8],
            recv_cap: ::cos_sdk::CapHandle,
            reply: &mut [u8],
        ) -> Result<(usize, ::cos_sdk::CapHandle), ::cos_sdk::IpcError> {
            match badge {
                #arms
                _ => Err(::cos_sdk::IpcError::InterfaceMismatch),
            }
        }
    }
}
