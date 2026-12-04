//! Static Starstream analysis over syntax and shared language types.

pub mod abi;
pub mod aggregate;
pub mod annotations;
pub mod artifact;
pub mod capture;
pub mod calls;
#[cfg(typecheck_mode = "run")]
pub mod configuration;
pub mod control;
pub mod declaration;
pub mod effects;
#[cfg(typecheck_mode = "enum-payload-origins")]
mod enum_payload_origin;
pub mod host;
pub mod invoke;
#[cfg(typecheck_mode = "graph")]
pub mod link;
#[cfg(typecheck_mode = "graph")]
pub mod module_graph;
pub mod names;
pub mod parameters;
pub mod plan;
pub mod product;
pub mod product_coverage;
pub mod pattern_coverage;
pub mod qualified;
pub mod record;
mod record_coverage;
pub mod resource_flow;
pub mod resource_scope;
pub mod schemes;
#[cfg(typecheck_mode = "schemes")]
pub mod scheme_observer;
pub mod source_yields;
pub mod token;
pub mod types;
pub mod utxo;
pub mod validate;
pub mod variants;
