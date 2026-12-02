//! Resolved callable targets shared by checked code and its consumers.

use crate::host::HostFunction;
use k::builtin::string;

k::sorts! { CallTarget; }

#[k::constructors(sort = CallTarget, result = k::KResult, internal)]
pub enum Callee {
    #[k::syntax("#callScriptTarget({name})")]
    Script { name: string::String },
    #[k::syntax("#callHostTarget({function})")]
    Host { function: HostFunction },
}
