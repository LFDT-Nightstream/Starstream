//! Construct enum values and select the first full pattern that matches.

use super::{Activation, DestinationKind::SelectVariant, Environment, Receiver, Step};
use crate::guest::Guest;
use crate::image::{
    Application, Arguments, Code, CompiledVariant, EvaluatedValue::Value, Instruction,
    RuntimeValue, ValueData, VariantBranch,
};
use k::builtin::{Int, List, Map, list, map};
use starstream_typed_ast::aggregate::{Binding, TypedVariantBinding};

k::sorts! { VariantBindingMatch; VariantStep: k::KItem; }

#[k::constructors(sort = VariantBindingMatch, result = k::KResult, internal)]
pub enum BindingResult {
    #[k::syntax("#variantBindingsMatch({locals})")]
    Matched { locals: Map<Int, RuntimeValue> },
    #[k::syntax("#variantBindingsMiss")]
    Mismatch(),
}

#[k::constructors(sort = VariantStep, result = k::KResult, internal)]
pub enum Choice {
    #[k::syntax(
        "#decideVariantArm({receiver}, {operand}, {body}, {rest}, {binding}, {activation})"
    )]
    Decide {
        receiver: Receiver,
        operand: RuntimeValue,
        body: Code,
        rest: List<VariantBranch>,
        binding: VariantBindingMatch,
        activation: Activation,
    },
}

#[k::function(partial, internal)]
pub fn BindVariantFields(
    bindings: k::Term<List<TypedVariantBinding>>,
    fields: k::Term<List<RuntimeValue>>,
    candidate: k::Term<VariantBindingMatch>,
) -> k::Term<VariantBindingMatch>;

#[k::function(partial)]
fn BindRuntimeNestedVariant(
    value: k::Term<RuntimeValue>,
    tag: k::Term<Int>,
    bindings: k::Term<List<TypedVariantBinding>>,
    candidate: k::Term<VariantBindingMatch>,
) -> k::Term<VariantBindingMatch>;

k::equations! {
    for BindVariantFields;
    prior_field_mismatch: (_, _, BindingResult::Mismatch()) => BindingResult::Mismatch();
    all_fields: ([], _, result @ BindingResult::Matched(_)) => result;
    name_field: ([Binding::Field(index, slot, _), rest @ ..], fields, BindingResult::Matched(locals)) =>
        BindVariantFields(rest, fields, BindingResult::Matched(map::update(locals, slot, list::get(fields, index))));
    destructure_nested_field: ([Binding::NestedVariant(index, _, tag, bindings), rest @ ..], fields, result @ BindingResult::Matched(_)) =>
        BindVariantFields(rest, fields, BindRuntimeNestedVariant(list::get(fields, index), tag, bindings, result));
}

k::equations! {
    for BindRuntimeNestedVariant;
    #[k::requires(tag == expected)]
    nested_tag_matches: (ValueData::Variant(tag, fields), expected, bindings, candidate) =>
        BindVariantFields(bindings, fields, candidate);
    #[k::equation(owise)]
    nested_tag_mismatch: (_, _, _, _) => BindingResult::Mismatch();
}

k::rules! {
    for Guest;
    use Step::{Apply, Evaluate, Execute, Resolve, SignalTrap};

    construct_variant: {
        k: [Apply(receiver, Application::Variant(index), Arguments::End(), fields, dest, activation), ..],
    } => { k: [Evaluate(receiver, Value(ValueData::Variant(index, fields)), dest, activation), ..] };
    evaluate_match_subject: {
        k: [Execute(receiver, Instruction::MatchVariant(subject, arms), activation), ..],
    } => { k: [Resolve(receiver, subject, SelectVariant(arms), activation), ..] };
    #[k::requires(index == expected)]
    check_variant_arm: {
        k: [Evaluate(receiver, Value(ValueData::Variant(index, fields)),
            SelectVariant([CompiledVariant::Case(expected, bindings, body), rest @ ..]),
            Environment::Activation(arguments, locals)), ..],
    } => { k: [Choice::Decide(receiver, ValueData::Variant(index, fields), body, rest,
        BindVariantFields(bindings, fields, BindingResult::Matched(locals)), Environment::Activation(arguments, locals)), ..] };
    commit_variant_arm: {
        k: [Choice::Decide(receiver, _, body, _, BindingResult::Matched(locals), Environment::Activation(arguments, _)), ..],
    } => { k: [Execute(receiver, body, Environment::Activation(arguments, locals)), ..] };
    try_next_variant_arm: {
        k: [Choice::Decide(receiver, operand, _, rest, BindingResult::Mismatch(), activation), ..],
    } => { k: [Evaluate(receiver, Value(operand), SelectVariant(rest), activation), ..] };
    #[k::requires(index != expected)]
    skip_variant_arm: {
        k: [Evaluate(receiver, Value(ValueData::Variant(index, fields)),
            SelectVariant([CompiledVariant::Case(expected, _, _), rest @ ..]), activation), ..],
    } => { k: [Evaluate(receiver, Value(ValueData::Variant(index, fields)), SelectVariant(rest), activation), ..] };
    take_default_arm: {
        k: [Evaluate(receiver, Value(ValueData::Variant(_, _)),
            SelectVariant([CompiledVariant::Default(body), _rest @ ..]), activation), ..],
    } => { k: [Execute(receiver, body, activation), ..] };
    no_variant_arm: {
        k: [Evaluate(receiver, Value(ValueData::Variant(_, _)), SelectVariant([]), _), ..],
    } => { k: [SignalTrap(receiver, "nonexhaustive-variant-match"), ..] };
}
