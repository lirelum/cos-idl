use cos_idl::model::{Kind, Schema};

#[test]
fn structural_descriptor_is_sorted_and_commits_to_cap_type() {
    let input = r#"
        opaque Buffer;
        opaque Other;
        struct Size { x: u32, y: u32 }
        enum Format: u32 { Png = 2, Bmp = 1 }
        interface Image {
            2: format_id(data: cap<Buffer>) -> Format;
            1: dimensions(data: cap<Buffer>) -> Size;
        }
    "#;
    let parse = |s: &str| Schema::parse([("formats::image", s)]).unwrap();
    let schema = parse(input);
    assert_eq!(
        schema.descriptor("Image"),
        "interface Image {\n  1: dimensions(cap<Buffer>) -> {u32,u32};\n  2: format_id(cap<Buffer>) -> enum(u32){1,2};\n}"
    );
    let hash = schema.hash("Image");
    assert_eq!(hash, 0xd185830b12aa67d998b87ec44a97fa9b);
    assert_eq!(parse(&input.replace("x:", "width:")).hash("Image"), hash);
    for change in [
        input.replace("<Buffer>", "<Other>"),
        input.replace("y: u32", "y: u64"),
        input.replace("Png = 2", "Png = 3"),
    ] {
        assert_ne!(parse(&change).hash("Image"), hash);
    }
}

#[test]
fn explicit_imports_and_facet_authority() {
    let core = ("core::base", "interface Base { 1: get() -> cap; }");
    let app = (
        "apps::demo",
        "use core::base::Base; interface Service { 1: send(c: cap<Base>) -> void; } object Demo { facet base: Base[2]; facet control: Service; }",
    );
    let schema = Schema::parse([core, app]).unwrap();
    let Kind::Object(facets) = &schema.decl("Demo").kind else {
        panic!()
    };
    assert_eq!((facets[0].badge, facets[0].grant), (2, false));
    assert_eq!((facets[1].badge, facets[1].grant), (4, true));
    assert!(Schema::parse([core, ("apps::demo", "passive Demo { interface Base; }")]).is_err());
    assert!(
        Schema::parse([core, app, ("core::bad", "use apps::demo::Service;")])
            .unwrap_err()
            .contains("cannot import")
    );
}

#[test]
fn invalid_schemas_report_source_locations() {
    for (input, reason) in [
        ("interface A { 0: x() -> void; }", "positive"),
        (
            "interface A { 1: x() -> void; 1: y() -> void; }",
            "duplicate ordinal",
        ),
        (
            "interface A { 1: x(a: cap, b: cap) -> void; }",
            "one capability",
        ),
        ("interface A { 1: x() -> bytes; }", "max_len"),
        ("interface A { 1: x(v: cap<Missing>) -> void; }", "Missing"),
        ("struct A { v: bytes }", "fixed-size"),
        ("struct A { v: B } struct B { v: A }", "recursive"),
        ("object A { facet v: B[0]; }", "role"),
        ("enum A: u32 { One = 1, Two = 1 }", "discriminant"),
        ("struct A { bad u32 }", "expected"),
    ] {
        let msg =
            Schema::parse([("core::test", format!("// comment\n{input}").as_str())]).unwrap_err();
        assert!(
            msg.starts_with("idl/core/test.cos:2:") && msg.contains(reason),
            "{msg}"
        );
    }
}
