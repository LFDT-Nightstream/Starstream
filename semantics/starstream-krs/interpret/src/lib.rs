//! Starstream interpreter and its internal executable representation.

mod capability;
pub mod image;
pub mod integer;
mod link;
pub mod lower;
mod lower_graph;
mod lower_token;
mod lower_utxo;
mod lower_value;
pub mod prepare;
pub mod value;

pub mod configuration;
mod embedding;
pub mod guest;
pub mod host;
pub mod reading;
pub mod runtime;
