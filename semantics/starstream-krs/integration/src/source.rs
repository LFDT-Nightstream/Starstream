//! Parse Starstream source and resolve the supported source constructs into the program image.

pub mod abi;
pub mod control;
pub mod elaborate;
pub mod product;
pub mod syntax;
pub use starstream_typecheck::{annotations::Annotated, names::IdentifierText, types};
pub mod utxo;

use self::abi::CollectAbis;
use self::utxo::{CheckedResource, ElaborateFields, ElaborateResource, Fields, Resource};
use crate::Machine;
use crate::image::{
    AggregateType, Entries, Expression, Image, Members, Program, Storage, ValueType,
    ValueTypes,
};
use elaborate::{Binding, BindingPlace, BoundName, CodeResult, ElaborateBody, ResolvedCode};
use k::builtin::{Int, Map, map, string};
use starstream_syntax::abi::{AbiDeclaration, AbiSignatures};
use starstream_syntax::utxo::Utxo;
pub use syntax::*;
use types::Expected;

k::sorts! {
    Frontend: k::KItem;
    RuntimeInput;
    impl RuntimeInput for Program, SourceProgram;
}

#[k::constructors(sort = Frontend, result = k::KResult, internal)]
pub enum Start {
    #[k::syntax("#staticRejected")]
    Rejected(),
    #[k::syntax("#loadProgram({input})")]
    Load { input: RuntimeInput },
    #[k::syntax("#visitSource({source}, {abis})")]
    Visit {
        source: SourceProgram,
        abis: Map<SourceIdentifier, AbiSignatures>,
    },
    #[k::syntax("#bindParameters({name}, {parameters}, {slot}, {bindings}, {ty}, {body})")]
    BindParameters {
        name: SourceIdentifier,
        parameters: Parameters,
        slot: Int,
        bindings: Map<SourceIdentifier, Binding>,
        ty: ValueType,
        body: Body,
    },
    #[k::syntax("#loadResource({name}, {definition})")]
    LoadResource {
        name: SourceIdentifier,
        definition: CheckedResource,
    },
    #[k::syntax("#loadScript({name}, {resolved})")]
    LoadScript {
        name: SourceIdentifier,
        resolved: CodeResult,
    },
}

k::rules! {
    for Machine;
    use Start::*;
    use Declaration::*;
    use FormalParameters::*;
    use BoundName::Bound;

    collect_source_declarations: {
        k: [Load(source), ..],
    } => { k: [Visit(source, CollectAbis(source, map::empty())), ..] } where source: SourceProgram;
    load_source_declarations: {
        k: [Visit(SourceDeclarations::More(head, rest), abis), ..],
    } => { k: [Visit(head, abis), Visit(rest, abis), ..] };
    abi_checked_on_resource_use: {
        k: [Visit(AbiDeclaration::Declare(_, _), _), ..],
    } => { k: [..] };
    load_resolved_image: {
        k: [Load(program), ..], image: _,
    } => { k: [..], image: program } where program: Program;
    begin_source_resource: {
        k: [Visit(Utxo::WithStorage(name, fields, members), abis), ..],
    } => {
        k: [LoadResource(name, ElaborateResource(ElaborateFields(fields, Storage::End(), map::empty()), members, abis)), ..],
    };
    begin_resource_without_storage: {
        k: [Visit(Utxo::WithoutStorage(name, members), abis), ..],
    } => {
        k: [LoadResource(name, ElaborateResource(Fields::Valid(Storage::End(), map::empty()), members, abis)), ..],
    };
    install_source_resource: {
        k: [LoadResource(name, Resource::Valid(fields, constructors, methods)), ..],
        image: Image::Functions(scripts, helpers, rest),
    } => {
        k: [..], image: Image::Functions(scripts, helpers,
            Image::Resource(IdentifierText(name), fields, constructors, methods, rest)),
    };
    reject_source_resource: {
        k: [LoadResource(_, Resource::Invalid(reason)), ..], outcome: _,
    } => { k: [Rejected(), ..], outcome: reason };
    begin_source_script: {
        k: [Visit(Script(name, parameters, ty, body), _), ..],
    } => { k: [BindParameters(name, parameters, 0, map::empty(), Annotated(ty), body), ..] };
    begin_parameterless_script: {
        k: [Visit(ScriptWithoutParameters(name, ty, body), _), ..],
    } => { k: [LoadScript(name, ElaborateBody(body, Annotated(ty), map::empty())), ..] };
    begin_unit_script: {
        k: [Visit(UnitScript(name, parameters, body), _), ..],
    } => { k: [BindParameters(name, parameters, 0, map::empty(), AggregateType::Unit(), body), ..] };
    begin_parameterless_unit_script: {
        k: [Visit(UnitScriptWithoutParameters(name, body), _), ..],
    } => { k: [LoadScript(name, ElaborateBody(body, AggregateType::Unit(), map::empty())), ..] };
    #[k::requires(!map::in_keys(parameter, bindings))]
    bind_more_parameters: {
        k: [BindParameters(name, More(parameter, parameter_type, rest), slot, bindings, ty, body), ..],
    } => {
        k: [BindParameters(name, rest, slot + 1,
            map::update(bindings, parameter, Bound(BindingPlace::Argument(slot), Expected::Fixed(Annotated(parameter_type)), false)), ty, body), ..],
    };
    #[k::requires(map::in_keys(parameter, bindings))]
    reject_duplicate_parameter_before_tail: {
        k: [BindParameters(_, More(parameter, _, _), _, bindings, _, _), ..], outcome: _,
    } => { k: [Rejected(), ..], outcome: "duplicate-parameter" };
    #[k::requires(!map::in_keys(parameter, bindings))]
    bind_last_parameter: {
        k: [BindParameters(name, Last(parameter, parameter_type), slot, bindings, ty, body), ..],
    } => {
        k: [LoadScript(name, ElaborateBody(body, ty,
            map::update(bindings, parameter, Bound(BindingPlace::Argument(slot), Expected::Fixed(Annotated(parameter_type)), false)))), ..],
    };
    #[k::requires(map::in_keys(parameter, bindings))]
    reject_duplicate_last_parameter: {
        k: [BindParameters(_, Last(parameter, _), _, bindings, _, _), ..], outcome: _,
    } => { k: [Rejected(), ..], outcome: "duplicate-parameter" };
    install_source_image: {
        k: [LoadScript(name, ResolvedCode::Code(body)), ..], image: Image::Functions(entries, helpers, rest),
    } => {
        k: [..],
        image: Image::Functions(Entries::Entry(IdentifierText(name), body, entries), helpers, rest),
    };
    reject_source_image: {
        k: [LoadScript(_, ResolvedCode::Error(reason)), ..], outcome: _,
    } => { k: [Rejected(), ..], outcome: reason };
}
