//! Decode a KINK workspace fixture for the native compiler.

use std::error::Error;
use std::path::{Component, Path, PathBuf};

use serde_json::Value;
use starstream_compiler::{ModuleGraph, ModuleGraphError};
use starstream_types::{FileSystem, MemoryFs};

pub(super) const FIXTURE_ROOT: &str = "/fixture";
const SHA256LIB_PATH: &str = "target/wasm32-unknown-unknown/release/sha256lib.wasm";

pub(super) fn prebuilt_sha256lib(repository: &Path) -> PathBuf {
    std::env::var_os("STARSTREAM_UPSTREAM_SHA256LIB")
        .map_or_else(|| repository.join(SHA256LIB_PATH), PathBuf::from)
}

fn fixture_bytes(value: &Value) -> Result<Vec<u8>, Box<dyn Error>> {
    let encoded = value["$hex"].as_str().ok_or("expected fixture bytes")?;
    Ok(hex::decode(encoded)?)
}

fn fixture_list<'a>(inputs: &'a Value, key: &str) -> Result<&'a [Value], Box<dyn Error>> {
    match inputs.get(key) {
        Some(value) => Ok(value
            .as_array()
            .ok_or_else(|| format!("expected an array for {key}"))?),
        None => Ok(&[]),
    }
}

fn fixture_path(name: &str) -> Result<&Path, Box<dyn Error>> {
    let path = Path::new(name);
    if path.as_os_str().is_empty()
        || path
            .components()
            .any(|component| !matches!(component, Component::Normal(_)))
    {
        return Err(format!("invalid fixture path {}", path.display()).into());
    }
    Ok(path)
}

pub(super) type LoadedFixture = (PathBuf, Result<ModuleGraph, Vec<ModuleGraphError>>);

pub(super) fn load_fixture(
    inputs: &Value,
    repository: &Path,
) -> Result<LoadedFixture, Box<dyn Error>> {
    let root = Path::new(FIXTURE_ROOT);
    let primary = fixture_path(inputs["entry_path"].as_str().unwrap_or("main.star"))?;
    let entry_path = root.join(primary);
    let mut fixture = MemoryFs::new();
    fixture.insert(&entry_path, fixture_bytes(&inputs["source"])?);
    if inputs["needs_sha256lib"].as_bool().unwrap_or(false) {
        fixture.insert(
            root.join(SHA256LIB_PATH),
            std::fs::read(prebuilt_sha256lib(repository))?,
        );
    }

    let paths = fixture_list(inputs, "fixture_paths")?;
    let sources = fixture_list(inputs, "fixture_sources")?;
    if paths.len() != sources.len() {
        return Err("fixture paths and sources have different lengths".into());
    }
    for (name, source) in paths.iter().zip(sources) {
        let path = fixture_path(name.as_str().ok_or("expected a fixture path")?)?;
        if path == primary {
            return Err(format!("dependency repeats entry path {}", path.display()).into());
        }
        fixture.insert(root.join(path), fixture_bytes(source)?);
    }

    let mut fs = FileSystem::with_vfs(fixture);
    let graph = if inputs["workspace"].as_bool().unwrap_or(false) {
        ModuleGraph::from_workspace(&mut fs, root)
    } else {
        ModuleGraph::from_entry(&mut fs, &entry_path).map(|(graph, _)| graph)
    };
    Ok((entry_path, graph))
}
