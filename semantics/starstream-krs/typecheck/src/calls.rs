//! Resolve the callable names visible to a module's bodies.

use crate::annotations::Annotated;
use crate::host::RuntimeBindings;
use crate::names::IdentifierText;
use crate::plan::{Binding, BindingPlace, BoundName};
use crate::types::Expected;
use k::builtin::{Map, map};
use starstream_syntax::{Declaration, SourceDeclarations, SourceIdentifier, SourceProgram};
use starstream_typed_ast::call::Callee;
use starstream_typed_ast::host::HostSignature;
use starstream_typed_ast::value_type::{AggregateType, ValueType};

#[k::function(total, internal)]
pub fn CallableBindings(source: k::Term<SourceProgram>, catalog: k::Term<Map<k::builtin::string::String, HostSignature>>) -> k::Term<Map<SourceIdentifier, Binding>> {
    ScriptBindings(source, RuntimeBindings(source, catalog, map::empty()))
}

#[k::function(total, internal)]
pub fn ScriptBindings(
    source: k::Term<SourceProgram>, bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<Map<SourceIdentifier, Binding>>;

#[k::function(total, internal)]
pub fn ScriptBinding(name: k::Term<SourceIdentifier>, ty: k::Term<ValueType>) -> k::Term<Binding> {
    BoundName::Bound(BindingPlace::Callable(Callee::Script(IdentifierText(name))), Expected::Fixed(ty), false)
}

k::equations! {
    for ScriptBindings;
    declare_scripts: (SourceDeclarations::More(head, rest), bindings) =>
        ScriptBindings(rest, ScriptBindings(head, bindings));
    scalar_script: (Declaration::ScriptWithoutParameters(name, ty, _), bindings) =>
        map::update(bindings, name, ScriptBinding(name, Annotated(ty)));
    unit_script: (Declaration::UnitScriptWithoutParameters(name, _), bindings) =>
        map::update(bindings, name, ScriptBinding(name, AggregateType::Unit()));
    #[k::equation(owise)]
    other_declaration: (_, bindings) => bindings;
}
