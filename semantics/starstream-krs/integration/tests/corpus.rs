use starstream_compiler::parse_program;
use std::{fs, path::Path};

fn walk_star_files(dir: &Path, out: &mut Vec<std::path::PathBuf>) {
    for entry in fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            if path.file_name().is_some_and(|n| n == "native-divergence") {
                continue;
            }
            walk_star_files(&path, out);
        } else if path.extension().is_some_and(|ext| ext == "star") {
            out.push(path);
        }
    }
}

#[test]
fn handoff_fixtures_parse_in_starstream() {
    let mut files = Vec::new();
    walk_star_files(Path::new("kink/handoffs/fixtures"), &mut files);
    assert!(!files.is_empty(), "expected handoff .star fixtures");
    for source in files {
        let parsed = parse_program(&fs::read_to_string(&source).unwrap());
        assert!(!parsed.has_errors(), "{source:?}: {:?}", parsed.errors());
    }
}

#[test]
fn negative_source_fixtures_are_invalid_starstream() {
    let mut files = Vec::new();
    walk_star_files(Path::new("../syntax/kink/malformed"), &mut files);
    assert!(!files.is_empty(), "expected malformed .star fixtures");
    for path in files {
        let Ok(text) = fs::read_to_string(&path) else {
            continue;
        };
        let parsed = parse_program(&text);
        assert!(parsed.has_errors(), "{path:?} parsed successfully");
    }
}
