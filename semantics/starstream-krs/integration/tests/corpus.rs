use starstream_compiler::{parse_program, typecheck_program};
use std::{collections::HashSet, fs, path::Path};

#[test]
fn typed_image_providers_typecheck_in_starstream() {
    let flow = include_str!("../kink/FLOW.toml")
        .parse::<toml_edit::DocumentMut>()
        .unwrap();
    let root = Path::new("kink").join(flow["corpus"]["root"].as_str().unwrap());
    let mut checked = HashSet::new();
    for case in flow["program"].as_array_of_tables().unwrap() {
        let image = root.join(case["file"].as_str().unwrap());
        assert!(
            image.is_file(),
            "missing execution fixture {}",
            image.display()
        );
        let Some(source) = case
            .get("inputs")
            .and_then(|inputs| inputs.get("source"))
            .and_then(|source| source.get("$file"))
            .and_then(toml_edit::Item::as_str)
        else {
            continue;
        };
        let source = root.join(source);
        if !checked.insert(source.clone()) {
            continue;
        }
        let parsed = parse_program(&fs::read_to_string(&source).unwrap());
        assert!(!parsed.has_errors(), "{source:?}: {:?}", parsed.errors());
        typecheck_program(parsed.program().unwrap(), Default::default())
            .unwrap_or_else(|failure| panic!("{source:?}: {:?}", failure.errors));
    }
}

#[test]
fn negative_source_fixtures_are_invalid_starstream() {
    for entry in fs::read_dir("../syntax/kink/fixtures/invalid").unwrap() {
        let path = entry.unwrap().path();
        if path.extension().is_some_and(|ext| ext == "star") {
            let parsed = parse_program(&fs::read_to_string(&path).unwrap());
            assert!(parsed.has_errors(), "{path:?} parsed successfully");
        }
    }
}
