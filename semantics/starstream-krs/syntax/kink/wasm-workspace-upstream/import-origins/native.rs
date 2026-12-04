//! Project the pinned workspace loader's typed import edges.

use serde_json::{Value, json};
use starstream_compiler::ModuleGraph;
use starstream_types::FileSystem;
use std::{error::Error, path::Path};

fn main() -> Result<(), Box<dyn Error>> {
    let arg = std::env::args_os()
        .nth(1)
        .ok_or("Expected workspace directory")?;
    let root = Path::new(&arg).canonicalize()?;
    let graph = ModuleGraph::from_workspace(&mut FileSystem::new(), &root)
        .map_err(|errors| format!("Expected resolved workspace: {errors:?}"))?;
    let relative = |id| -> Result<String, Box<dyn Error>> {
        let path = graph.module(id).abs_path.strip_prefix(&root)?;
        Ok(path
            .to_str()
            .ok_or("Expected UTF-8 fixture path")?
            .to_owned())
    };
    let mut modules = serde_json::Map::new();
    for module in graph.modules() {
        let edges = graph
            .edges_of(module.id)
            .iter()
            .map(|edge| {
                let span = edge.span.into_range();
                Ok(json!({
                    "definition": edge.def_index,
                    "target": relative(edge.target)?,
                    "span": [span.start, span.end],
                }))
            })
            .collect::<Result<Vec<Value>, Box<dyn Error>>>()?;
        modules.insert(relative(module.id)?, json!(edges));
    }
    println!("{}", json!(modules));
    Ok(())
}
