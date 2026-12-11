use std::fs::File;
use std::io::{BufReader, Read};
use std::path::Path;

use pgl_runs::{MemoryGeometry, Segment};
use protogalattice::{AppShape, LaneProtocol, LeanBlock, Package, Span};
use serde_json::Value;
use wasmtime::error::Context as _;
use wasmtime::{Result, ensure};

fn metadata(dir: &Path, filename: &str) -> Result<Value> {
    let path = dir.join(filename);
    Ok(serde_json::from_reader(BufReader::new(
        File::open(&path).with_context(|| format!("opening trusted package {}", path.display()))?,
    ))?)
}

fn number(meta: &Value, name: &str) -> Result<usize> {
    usize::try_from(
        meta[name]
            .as_u64()
            .with_context(|| format!("missing package field {name}"))?,
    )
    .map_err(Into::into)
}

fn bytes(dir: &Path, meta: &Value, name: &str) -> Result<Vec<u8>> {
    let file = meta["files"][name]
        .as_str()
        .with_context(|| format!("missing package file {name}"))?;
    let mut reader = BufReader::new(File::open(dir.join(file))?);
    let mut out = Vec::new();
    if file.ends_with(".xz") {
        lzma_rs::xz_decompress(&mut reader, &mut out)?;
    } else {
        reader.read_to_end(&mut out)?;
    }
    Ok(out)
}

pub(super) fn fprime(dir: &Path) -> Result<Package> {
    let (name, protocol, schema) = if dir.join("fprime_v2.json").try_exists()? {
        (
            "fprime_v2.json",
            LaneProtocol::CompactV2,
            "pgl-vectors/lane_package_v2/fprime_v2/v2",
        )
    } else {
        (
            "fprime_v1.json",
            LaneProtocol::V1,
            "pgl-vectors/lane_package/fprime_v1/v1",
        )
    };
    let meta = metadata(dir, name)?;
    ensure!(
        meta["schema"].as_str() == Some(schema),
        "unexpected F′ package schema"
    );
    Package::from_protocol_bytes(
        protocol,
        &bytes(dir, &meta, "ccs")?,
        &bytes(dir, &meta, "witness")?,
        number(&meta, "circuit_inputs")?,
    )
    .map_err(super::error)
}

pub(super) fn memory(dir: &Path, name: &str, template: &Segment) -> Result<(LeanBlock, usize)> {
    let meta = metadata(dir, &format!("memory_{name}.json"))?;
    let g = |name| number(&meta["geometry"], name);
    let geometry = MemoryGeometry {
        r: g("r")?,
        mu: g("mu")?,
        w_ts: g("w_ts")?,
        b_ops: g("b_ops")?,
        b_scan: g("b_scan")?,
        n: g("n")?,
        s_max: g("s_max")?,
    };
    let layout = &meta["layout"];
    let n = number(layout, "steps")?;
    let app = AppShape {
        width: number(layout, "app_width")?,
        aux: number(layout, "app_aux")?,
    };
    ensure!(
        geometry == template.geometry
            && app.width == template.state.len()
            && app.aux == 0
            && n > 0
            && geometry.n.is_multiple_of(n),
        "memory package differs from the trusted WASM circuit"
    );
    let spans = meta["spans"]
        .as_array()
        .context("missing package spans")?
        .iter()
        .map(|r| {
            let span = match r["span"].as_str() {
                Some("lane") => Span::Lane,
                Some("field") => Span::Field,
                _ => wasmtime::bail!("invalid package span"),
            };
            Ok((span, number(r, "len")?))
        })
        .collect::<Result<Vec<_>>>()?;
    let block = LeanBlock::from_bytes(
        &bytes(dir, &meta, "ccs")?,
        &bytes(dir, &meta, "witness")?,
        &bytes(dir, &meta, "next")?,
        geometry.block_words(app, n),
        &spans,
    )
    .map_err(super::error)?;
    Ok((block, n))
}
