use std::io;

#[allow(dead_code)]
#[path = "../../native-ast.rs"]
mod ast;

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let request: serde_json::Value = serde_json::from_reader(io::stdin().lock())?;
    if request["protocol"] != "kink-implementation/6" {
        return Err("unsupported KINK implementation protocol".into());
    }
    let input = &request["inputs"];
    let answer = match std::env::args().nth(1).as_deref() {
        Some("--parse") => ast::parse(input)?,
        Some("--parse-acceptance") => ast::acceptance(input)?,
        _ => return Err("expected a parser observation mode".into()),
    };
    serde_json::to_writer(io::stdout().lock(), &answer)?;
    Ok(())
}
