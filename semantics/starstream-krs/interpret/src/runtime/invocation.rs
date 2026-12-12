//! Validate externally supplied arguments before entering a checked export.

use super::token::{KnownDeclaredToken, KnownLiveToken, TokenState};
use super::utxo::{Instance, KnownLiveResource};
use crate::image::{
    AggregateType, LinkedDeclaration, LinkedEntry, RuntimeValue, ValueData, ValueType,
};
use crate::value::ValueMatchesType;
use k::builtin::{Bool, Int, List, Map, bool, kequal, list};
use starstream_typed_ast::{Parameter, TypedParameter};

#[k::function(partial, internal)]
pub fn ValidInvocation(
    entry: k::Term<LinkedDeclaration>,
    values: k::Term<List<RuntimeValue>>,
    instances: k::Term<Map<Int, Instance>>,
    tokens: k::Term<Map<Int, TokenState>>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn ValidArguments(
    parameters: k::Term<List<TypedParameter>>,
    values: k::Term<List<RuntimeValue>>,
    instances: k::Term<Map<Int, Instance>>,
    tokens: k::Term<Map<Int, TokenState>>,
) -> k::Term<Bool> {
    if list::size(parameters) == list::size(values) {
        AllArgumentsValid(parameters, values, instances, tokens, 0)
    } else {
        false
    }
}

#[k::function(partial, internal)]
pub fn AllArgumentsValid(
    parameters: k::Term<List<TypedParameter>>,
    values: k::Term<List<RuntimeValue>>,
    instances: k::Term<Map<Int, Instance>>,
    tokens: k::Term<Map<Int, TokenState>>,
    index: k::Term<Int>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn AcceptsArgument(
    parameter: k::Term<TypedParameter>,
    argument: k::Term<RuntimeValue>,
    instances: k::Term<Map<Int, Instance>>,
    tokens: k::Term<Map<Int, TokenState>>,
) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn UsesResourceHandle(ty: k::Term<ValueType>) -> k::Term<Bool>;

k::equations! {
    for ValidInvocation;
    callable_arguments: (LinkedEntry::Code(parameters, _), values, instances, tokens) =>
        ValidArguments(parameters, values, instances, tokens);
}

k::equations! {
    for AllArgumentsValid;
    #[k::requires(index < list::size(parameters))]
    next_parameter: (parameters, values, instances, tokens, index) =>
        bool::and(AcceptsArgument(list::get(parameters, index), list::get(values, index), instances, tokens),
            AllArgumentsValid(parameters, values, instances, tokens, index + 1));
    #[k::requires(index == list::size(parameters))]
    all_arguments_valid: (parameters, _, _, _, index) => true;
}

k::equations! {
    for AcceptsArgument;
    scalar: (Parameter::Parameter(_, _, ty), argument, _, _) => ValueMatchesType(ty, argument);
    #[k::requires(!UsesResourceHandle(ty))]
    ground_value: (Parameter::Value(_, _, ty), argument, _, _) => ValueMatchesType(ty, argument);
    wit_record: (Parameter::WitRecord(_, _, ty, _, _), argument, _, _) => ValueMatchesType(ty, argument);
    generic_token: (Parameter::Value(_, _, AggregateType::AnyToken()), ValueData::TokenHandle(id), _, tokens) =>
        KnownLiveToken(tokens, id);
    concrete_token: (Parameter::Value(_, _, AggregateType::ConcreteToken(declaration)), ValueData::TokenHandle(id), _, tokens) =>
        KnownDeclaredToken(tokens, id, declaration);
    generic_utxo: (Parameter::Value(_, _, AggregateType::AnyUtxo()), ValueData::Handle(id, declared), instances, _) =>
        KnownLiveResource(instances, id, declared);
    linked_resource: (Parameter::Resource(_, _, expected), ValueData::Handle(id, declared), instances, _) =>
        bool::and(kequal::eq(expected, declared), KnownLiveResource(instances, id, declared));
    #[k::equation(owise)]
    mismatched_argument: (_, _, _, _) => false;
}

k::equations! {
    for UsesResourceHandle;
    generic_token_type: (AggregateType::AnyToken()) => true;
    concrete_token_type: (AggregateType::ConcreteToken(_)) => true;
    generic_utxo_type: (AggregateType::AnyUtxo()) => true;
    #[k::equation(owise)]
    value_type: (_) => false;
}
