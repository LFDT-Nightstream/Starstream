//! Starstream interpreter and its internal executable representation.

pub mod image;
pub mod integer;
pub mod lower;
mod lower_graph;
pub mod prepare;
mod lower_utxo;

#[cfg(not(interpret_mode = "image"))]
pub mod guest;
#[cfg(not(interpret_mode = "image"))]
pub mod host;
#[cfg(not(interpret_mode = "image"))]
pub mod runtime;

#[cfg(not(interpret_mode = "image"))]
pub mod reading;
#[cfg(interpret_mode = "run")]
pub mod configuration;
