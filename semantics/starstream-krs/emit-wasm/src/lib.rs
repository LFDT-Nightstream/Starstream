//! Lower a checked scalar Starstream program to a core Wasm module.

mod component;
mod integer;
mod lower;

use component::EmitWorld;
use k::builtin::{Bool, KSequence, string};
use lower::EmitModule;
use starstream_typed_ast::{Program, TypedProgram};

k::sorts! {
    WasmControl: k::KItem;
}

#[k::constructors(sort = WasmControl, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#emitWasm({program}, {checked})")]
    Emit {
        program: TypedProgram,
        checked: Bool,
    },
}

#[k::configuration]
pub struct Codegen {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub wat: string::String,
    #[k::cell]
    pub wit: string::String,
}

impl Codegen {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] program: TypedProgram,
        #[k::config_var(name = "CHECK_OVERFLOWS", default = true)] check_overflows: Bool,
    ) -> Self {
        Self {
            k: k::k![Control::Emit(program, check_overflows)],
            wat: "",
            wit: "",
        }
    }
}

k::rules! {
    for Codegen;

    emit: {
        k: [Control::Emit(Program::Definitions(definitions), checked)], wat: _, wit: _,
    } => { k: [], wat: EmitModule(definitions, checked), wit: EmitWorld(definitions) };
}

#[k::end(finished)]
#[k::requires(string::ne(wat, ""))]
pub fn emitted(
    wat: k::Term<string::String>,
    k::cells! { wat: k::configuration::Cell(wat), .. }: Codegen,
) {
}
