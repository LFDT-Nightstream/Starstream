//! Assemble the emitter's core module and WIT with the native compiler's component libraries.

use std::error::Error;
use std::ffi::OsString;
use std::fs;
use wit_component::{ComponentEncoder, StringEncoding, embed_component_metadata};
use wit_parser::Resolve;

fn main() -> Result<(), Box<dyn Error>> {
    let arguments: Vec<OsString> = std::env::args_os().skip(1).collect();
    let [wat, wit, core_out, component_out] = arguments.as_slice() else {
        return Err("Usage: starstream-package-component <input.wat> <input.wit> <core.wasm> <component.wasm>".into());
    };

    let mut resolve = Resolve::default();
    let package = resolve.push_str(wit, &fs::read_to_string(wit)?)?;
    let world = resolve.select_world(&[package], Some("script"))?;
    let mut core = wat::parse_file(wat)?;
    embed_component_metadata(&mut core, &resolve, world, StringEncoding::UTF8, false)?;
    let component = ComponentEncoder::default()
        .module(&core)?
        .validate(true)
        .encode()?;

    fs::write(core_out, core)?;
    fs::write(component_out, component)?;
    Ok(())
}
