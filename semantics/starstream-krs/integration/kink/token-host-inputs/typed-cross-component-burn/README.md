# Typed burn on a host-loaded token

The caller and provider instantiate as distinct compiled components at the frozen Starstream pin.
Each coordinator has a borrowed host-token argument, and the typed burn import requires ownership.
Both executions load the provider token with `total = 42` and reach the canonical ABI refusal `cannot lift own resource from a borrow` before the burn callback runs.
This records the ownership carrier boundary for these fixtures.
The owning-component dispatch comparison needs a typed call that reaches the callback with an owned token, and separate observations for typed attach and detach.

The observer uses `starstream-runtime/tests/common/mod.rs` from the frozen revision as `runtime_common.rs` alongside `native.rs` in a scratch build directory.
Link it against the frozen runtime test dependencies and run it with the fixture directory and mode `preflight`, `same-component`, or `cross-component`.
The provenance binds the fixture bytes, runtime, executable, components, and captured mode outputs.
[Provenance](PROVENANCE.toml)
