//! Typed fixture transport for the composed transaction handoff.

mod transaction;

k::sorts! { Request: k::KItem; }

#[k::constructors(sort = Request, result = k::KResult)]
pub enum Operation {
    #[k::syntax("compile")]
    Compile(),
    #[k::syntax("run-test")]
    RunTest(),
    #[k::syntax("resolve-modules")]
    ResolveModules(),
}
