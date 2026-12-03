//! Render native artifacts in the format used by the upstream Wasm snapshots.

use std::{error::Error, io};
use wasmprinter::{Config, Print, PrintFmtWrite};

struct ExpandedMetadata<T>(T);

impl<T: Print> Print for ExpandedMetadata<T> {
    fn write_str(&mut self, text: &str) -> io::Result<()> {
        self.0.write_str(text)
    }

    fn print_custom_section(
        &mut self,
        name: &str,
        _binary_offset: u64,
        data: &[u8],
    ) -> io::Result<bool> {
        if name != "component-type" {
            return Ok(false);
        }

        let mut wat = String::new();
        Config::new()
            .print(data, &mut PrintFmtWrite(&mut wat))
            .map_err(io::Error::other)?;
        self.write_str("\n  (@custom \"component-type\"")?;
        for line in wat.lines().filter(|line| !line.is_empty()) {
            self.write_str("\n    ")?;
            self.write_str(line)?;
        }
        self.write_str("\n  )")?;
        Ok(true)
    }
}

pub(super) fn core_wat(bytes: &[u8]) -> Result<String, Box<dyn Error>> {
    let mut wat = String::new();
    Config::new()
        .fold_instructions(true)
        .print(bytes, &mut ExpandedMetadata(PrintFmtWrite(&mut wat)))?;
    Ok(wat.trim_end().to_owned())
}

pub(super) fn component_wit(bytes: &[u8]) -> Result<String, Box<dyn Error>> {
    let decoded = wit_component::decode(bytes)?;
    let resolve = decoded.resolve();
    let package = decoded.package();
    let dependencies = resolve.packages.iter().map(|(id, _)| id)
        .filter(|id| *id != package).collect::<Vec<_>>();
    let mut printer = wit_component::WitPrinter::default();
    printer.emit_docs(true);
    printer.print(resolve, package, &dependencies)?;
    Ok(printer.output.to_string().trim_end().to_owned())
}
