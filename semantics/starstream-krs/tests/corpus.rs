use starstream_compiler::{parse_program, typecheck_program};
use std::{
    fs,
    path::{Path, PathBuf},
};

fn sources(directory: &str) -> impl Iterator<Item = PathBuf> {
    fs::read_dir(directory)
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "star"))
}

#[test]
fn corpus_programs_typecheck_in_starstream() {
    for path in sources("kink/cases")
        .chain(sources("kink/parameterized"))
        .chain(sources("kink/parameterized/upstream-i64"))
        .chain(sources("kink/support"))
    {
        let parsed = parse_program(&fs::read_to_string(&path).unwrap());
        assert!(!parsed.has_errors(), "{path:?}: {:?}", parsed.errors());
        typecheck_program(parsed.program().unwrap(), Default::default())
            .unwrap_or_else(|failure| panic!("{path:?}: {:?}", failure.errors));
    }
}

#[test]
fn parse_negatives_are_invalid_starstream() {
    for path in sources("kink/invalid") {
        let parsed = parse_program(&fs::read_to_string(&path).unwrap());
        assert!(parsed.has_errors(), "{path:?} parsed successfully");
    }
}

#[test]
fn borrowed_utxo_text_matches_native_source() {
    let flow = include_str!("../kink/FLOW.toml")
        .parse::<toml_edit::DocumentMut>()
        .unwrap();
    let root = Path::new("kink").join(flow["corpus"]["root"].as_str().unwrap());
    for program in flow["program"].as_array_of_tables().unwrap() {
        let Some(text) = program
            .get("variables")
            .and_then(|v| v.get("BORROWED_UTXO"))
        else {
            continue;
        };
        let source = program["inputs"]["borrowed_utxo_source"]["$file"]
            .as_str()
            .unwrap();
        assert_eq!(
            text.as_str().unwrap(),
            fs::read_to_string(root.join(source)).unwrap(),
            "{source}"
        );
    }
}

#[test]
fn kink_dependency_text_matches_upstream_source() {
    let flow = include_str!("../kink/FLOW.toml")
        .parse::<toml_edit::DocumentMut>()
        .unwrap();
    let root = Path::new("kink").join(flow["corpus"]["root"].as_str().unwrap());
    for program in flow["program"].as_array_of_tables().unwrap() {
        let Some(text) = program.get("variables").and_then(|v| v.get("DEPENDENCY")) else {
            continue;
        };
        let inputs = &program["inputs"];
        let entry = root.join(program["file"].as_str().unwrap());
        let expected_path = entry
            .parent()
            .unwrap()
            .join(inputs["dependency_path"].as_str().unwrap());
        let supplied_path = root.join(inputs["dependency_source"]["$file"].as_str().unwrap());
        assert_eq!(
            expected_path.canonicalize().unwrap(),
            supplied_path.canonicalize().unwrap()
        );
        assert_eq!(
            text.as_str().unwrap(),
            fs::read_to_string(&supplied_path).unwrap(),
            "{}",
            supplied_path.display()
        );
    }
}
