//! Static Starstream analysis over syntax and shared language types.

pub mod abi;
pub mod annotations;
pub mod artifact;
pub mod calls;
#[cfg(typecheck_mode = "run")]
pub mod configuration;
pub mod control;
pub mod declaration;
#[cfg(typecheck_mode = "graph")]
pub mod module_graph;
pub mod host;
pub mod names;
pub mod parameters;
pub mod plan;
pub mod product;
pub mod types;
pub mod utxo;
pub mod validate;
