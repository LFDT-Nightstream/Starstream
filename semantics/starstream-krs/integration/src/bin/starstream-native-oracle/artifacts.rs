//! Render native component WIT artifacts.

use std::error::Error;

pub(super) fn component_wit(bytes: &[u8]) -> Result<String, Box<dyn Error>> {
    let decoded = wit_component::decode(bytes)?;
    let resolve = decoded.resolve();
    let package = decoded.package();
    let dependencies = resolve
        .packages
        .iter()
        .map(|(id, _)| id)
        .filter(|id| *id != package)
        .collect::<Vec<_>>();
    let mut printer = wit_component::WitPrinter::default();
    printer.emit_docs(true);
    printer.print(resolve, package, &dependencies)?;
    Ok(printer.output.to_string().trim_end().to_owned())
}
