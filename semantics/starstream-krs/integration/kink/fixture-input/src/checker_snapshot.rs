//! Transport the native source checker snapshot without running a checker.

use crate::Request;
use k::builtin::{KSequence, string};

#[k::configuration]
pub struct CheckerSnapshot {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell]
    pub source: string::String,
    #[k::cell]
    pub phase: string::String,
    #[k::cell]
    pub rendered: string::String,
}

impl CheckerSnapshot {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "SOURCE")] source: string::String,
    ) -> Self {
        Self { k: k::k![], operation, source, phase: "", rendered: "" }
    }
}
