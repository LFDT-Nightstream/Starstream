//! Standalone source checking, using the same elaboration rules as execution.

use crate::image::{Entries, Image, Program};
use crate::source::{SourceProgram, Start};
use k::builtin::{KSequence, string};

k::sorts! {
    CheckControl: k::KItem;
}

#[k::constructors(sort = CheckControl, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#finishSourceCheck")]
    Finish(),
}

#[k::configuration]
pub struct Machine {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub image: Program,
    #[k::cell]
    pub outcome: string::String,
}

impl Machine {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] pgm: SourceProgram) -> Self {
        Self {
            k: k::k![Start::Load(pgm), Control::Finish()],
            image: Image::Functions(Entries::End(), Entries::End(), Image::End()),
            outcome: "running",
        }
    }
}

k::rules! {
    for Machine;

    finish_source_check: {
        k: [Control::Finish()], outcome: "running",
    } => { k: [], outcome: "completed" };
}
