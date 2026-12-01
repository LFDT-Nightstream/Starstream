//! Composed values and ordered, scoped match arms.

use crate::{
    AnnotationName, Block, Execution, Expr, IdentifierText, LocalAnnotation,
    RecordArgument::RecordValue, RecordFields, RecordMemberFits, RecordWitName, Value,
    VariantCases, VariantPatternMatches, VariantPatternType, VariantValueSyntax::VariantValue,
};
use k::KResult;
use k::builtin::{Bool, Id, Int, List, Map, bool, list, map, string};

k::sorts! {
    TypeShape;
    impl TypeShape for LocalAnnotation;
    impl TypeShape for Id;
    CompoundType: TypeShape;
    MatchFields;
    MatchArm;
    MatchArms;
    MatchResult;
    PatternBinding;
    NamedInitializers;
    NamedInitializer;
}

// The rule grammar reserves a higher lexical precedence for anonymous K variables.
#[k::token(regex = r"_", prec = 0)]
pub struct WildcardPatternToken(pub String);

#[k::constructors(sort = CompoundType, result = KResult)]
#[k::precedence((Optional, Result, Tuple))]
pub enum TypeSyntax {
    #[k::syntax("Option<{inner}>")]
    Optional { inner: TypeShape },
    #[k::syntax("Result<{ok}, {err}>")]
    Result { ok: TypeShape, err: TypeShape },
    #[k::syntax("({left}, {right})")]
    Tuple { left: TypeShape, right: TypeShape },
}

#[k::constructors(sort = Expr, result = KResult)]
#[k::precedence((TupleExpression, UnitLiteral, NamedFieldPattern, NamedVariant, Match))]
pub enum StructuredExpression {
    #[k::syntax("({left}, {right})", prefer)]
    #[k::seqstrict]
    TupleExpression { left: Expr, right: Expr },
    #[k::syntax("()")]
    UnitLiteral(),
    #[k::syntax("{ty}::{case} {{ {fields} }}")]
    NamedFieldPattern {
        ty: VariantPatternType,
        case: Id,
        fields: MatchFields,
    },
    #[k::syntax("{ty}::{case} {{ {fields} }}")]
    NamedVariant {
        ty: VariantPatternType,
        case: Id,
        fields: NamedInitializers,
    },
    #[k::syntax("match {subject} {{ {arms} }}")]
    #[k::strict(subject)]
    Match { subject: Expr, arms: MatchArms },
}

#[k::constructors(sort = NamedInitializer, result = KResult, internal)]
pub enum Initializer {
    #[k::syntax("#namedInitializer({name}, {value})")]
    Field { name: Id, value: Expr },
}

#[k::constructors(sort = NamedInitializers, result = KResult)]
#[k::precedence((Last, Trailing) > right(More))]
pub enum Initializers {
    #[k::syntax("{name}: {value}")]
    Last { name: Id, value: Expr },
    #[k::syntax("{name}: {value},")]
    Trailing { name: Id, value: Expr },
    #[k::syntax("{name}: {value}, {rest}")]
    More {
        name: Id,
        value: Expr,
        rest: NamedInitializers,
    },
}

#[k::function(total, internal)]
pub fn VariantInitializers(fields: k::Term<NamedInitializers>) -> k::Term<Map<Id, Expr>>;

k::equations! {
    for VariantInitializers;
    use Initializers::*;
    last_initializer: (Last(name, value)) => map::update(map::empty(), name, value);
    trailing_initializer: (Trailing(name, value)) => map::update(map::empty(), name, value);
    next_initializer: (More(name, value, rest)) =>
        map::update(VariantInitializers(rest), name, value);
}

// Component lowering evaluates named payloads in declaration order.
#[k::function(partial, internal)]
pub fn DeclaredVariantInitializers(
    cases: k::Term<VariantCases>,
    selected: k::Term<Id>,
    values: k::Term<Map<Id, Expr>>,
) -> k::Term<List<NamedInitializer>>;

k::equations! {
    for DeclaredVariantInitializers;
    use crate::VariantCaseList::*;
    use crate::VariantCaseSyntax::Fields;
    last_case_initializers: (Last(Fields(name, fields)), name, values) =>
        DeclaredFieldInitializers(fields, values);
    trailing_case_initializers: (Trailing(Fields(name, fields)), name, values) =>
        DeclaredFieldInitializers(fields, values);
    matching_case_initializers: (More(Fields(name, fields), _), name, values) =>
        DeclaredFieldInitializers(fields, values);
    #[k::equation(owise)]
    other_case_initializers: (More(_, rest), name, values) =>
        DeclaredVariantInitializers(rest, name, values);
}

#[k::function(partial, internal)]
pub fn DeclaredFieldInitializers(
    fields: k::Term<RecordFields>,
    values: k::Term<Map<Id, Expr>>,
) -> k::Term<List<NamedInitializer>>;

k::equations! {
    for DeclaredFieldInitializers;
    use crate::RecordFieldList::*;
    use Initializer::Field;
    #[k::requires(map::in_keys(name, values))]
    last_declared_initializer: (Last(name, _), values) =>
        list::item(Field(name, map::get(values, name)));
    #[k::requires(map::in_keys(name, values))]
    trailing_declared_initializer: (Trailing(name, _), values) =>
        list::item(Field(name, map::get(values, name)));
    #[k::requires(map::in_keys(name, values))]
    next_declared_initializer: (More(name, _, rest), values) =>
        list::concat(list::item(Field(name, map::get(values, name))), DeclaredFieldInitializers(rest, values));
}

#[k::constructors(sort = Execution, result = KResult, internal)]
#[k::precedence((Build, Store))]
pub enum VariantConstruction {
    #[k::syntax("#buildNamedVariant({ty}, {case}, {pending}, {values})")]
    Build {
        ty: VariantPatternType,
        case: Id,
        pending: List<NamedInitializer>,
        values: Map<string::String, Value>,
    },
    #[k::syntax("#storeNamedVariantField({ty}, {case}, {field}, {pending}, {values})")]
    Store {
        ty: VariantPatternType,
        case: Id,
        field: Id,
        pending: List<NamedInitializer>,
        values: Map<string::String, Value>,
    },
}

k::rules! {
    for crate::Machine;
    use crate::Expression::ConstructVariant;
    use crate::VariantPatternTypeSyntax::Named;
    use Initializer::Field;
    use StructuredExpression::NamedVariant;
    use VariantConstruction::*;

    begin_named_variant: {
        k: [NamedVariant(Named(ty), case, fields), ..], variant_definitions: { ty -> cases, .. },
    } => {
        k: [Build(Named(ty), case, DeclaredVariantInitializers(cases, case, VariantInitializers(fields)), map::empty()), ..],
    };
    evaluate_named_variant_field: {
        k: [Build(ty, case, [Field(field, value), rest @ ..], values), ..],
    } => {
        k: [value, Store(ty, case, field, rest, values), ..],
    };
    store_named_variant_field: {
        k: [value, Store(ty, case, field, rest, values), ..],
    } => { k: [Build(ty, case, rest, map::update(values, RecordWitName(field), value)), ..] }
    where value: Value;
    build_named_variant: {
        k: [Build(ty, case, [], values), ..],
    } => { k: [ConstructVariant(ty, case, RecordValue(values)), ..] };
}

#[k::constructors(sort = Block, result = KResult)]
#[k::precedence((ScopedBlock, LetTuple, LetIntegerElse))]
pub enum StructuredBlock {
    #[k::syntax("{{ {body} }}", prefer)]
    ScopedBlock { body: Block },
    #[k::syntax("let ({left}, {right}) = {value}; {rest}")]
    #[k::strict(value)]
    LetTuple {
        left: Expr,
        right: Expr,
        value: Expr,
        rest: Block,
    },
    #[k::syntax("let {pattern} = {value} else {{ {fallback} }}; {rest}")]
    #[k::strict(value)]
    LetIntegerElse {
        pattern: Int,
        value: Expr,
        fallback: Block,
        rest: Block,
    },
}

#[k::constructors(sort = Value, result = KResult, internal)]
pub enum TupleValueSyntax {
    #[k::syntax("#tupleValue({left}, {right})")]
    TupleValue { left: Value, right: Value },
}

#[k::constructors(sort = MatchFields, result = KResult)]
#[k::precedence((FinalField) > right(MoreFields))]
pub enum FieldPatterns {
    #[k::syntax("{name}")]
    FinalField { name: Id },
    #[k::syntax("{name}, {rest}")]
    MoreFields { name: Id, rest: MatchFields },
}

#[k::constructors(sort = MatchArm, result = KResult)]
pub enum Arm {
    #[k::syntax("{pattern} => {{ {body} }}")]
    Case { pattern: Expr, body: Block },
}

#[k::constructors(sort = MatchArms, result = KResult)]
#[k::precedence((Last, Trailing) > right(More))]
pub enum Arms {
    #[k::syntax("{arm}")]
    Last { arm: MatchArm },
    #[k::syntax("{arm},")]
    Trailing { arm: MatchArm },
    #[k::syntax("{arm}, {rest}")]
    More { arm: MatchArm, rest: MatchArms },
}

#[k::constructors(sort = PatternBinding, result = KResult, internal)]
pub enum Binding {
    #[k::syntax("#patternBinding({name}, {value})")]
    Entry { name: Id, value: Value },
}

#[k::constructors(sort = MatchResult, result = KResult, internal)]
#[k::precedence((Matched, Mismatched))]
pub enum MatchDecision {
    #[k::syntax("#matched({bindings})")]
    Matched { bindings: List<PatternBinding> },
    #[k::syntax("#mismatched")]
    Mismatched(),
}

#[k::constructors(sort = Execution, result = KResult, internal)]
#[k::precedence((SelectArm, PrepareArm, TryArm, InstallBindings, InstallBinding))]
pub enum MatchControl {
    #[k::syntax("#selectArm({subject}, {arms})")]
    SelectArm { subject: Value, arms: MatchArms },
    #[k::syntax("#prepareArm({subject}, {arm}, {rest})")]
    PrepareArm {
        subject: Value,
        arm: MatchArm,
        rest: Execution,
    },
    #[k::syntax("#tryArm({decision}, {body}, {rest})")]
    TryArm {
        decision: MatchResult,
        body: Block,
        rest: Execution,
    },
    #[k::syntax("#installBindings({bindings}, {body})")]
    InstallBindings {
        bindings: List<PatternBinding>,
        body: Block,
    },
    #[k::syntax("#installBinding({binding}, {rest}, {body})")]
    InstallBinding {
        binding: PatternBinding,
        rest: List<PatternBinding>,
        body: Block,
    },
}

#[k::function(partial, internal)]
pub fn ShapeName(ty: k::Term<TypeShape>) -> k::Term<string::String>;

k::equations! {
    for ShapeName;
    use TypeSyntax::*;
    option_shape: (Optional(inner)) =>
        string::concat("option<", string::concat(ShapeName(inner), ">"));
    result_shape: (Result(ok, err)) =>
        string::concat("result<", string::concat(ShapeName(ok), string::concat(",", string::concat(ShapeName(err), ">"))));
    tuple_shape: (Tuple(left, right)) =>
        string::concat("tuple<", string::concat(ShapeName(left), string::concat(",", string::concat(ShapeName(right), ">"))));
}

#[k::equation]
fn scalar_shape_name(
    annotation: LocalAnnotation,
    k::term![ShapeName(annotation)]: k::Term<string::String>,
) -> k::Term<string::String> {
    AnnotationName(annotation)
}

#[k::equation]
fn nominal_shape_name(
    name: Id,
    k::term![ShapeName(name)]: k::Term<string::String>,
) -> k::Term<string::String> {
    RecordWitName(name)
}

#[k::function(total, internal)]
pub fn IsOptionTag(id: k::Term<Id>) -> k::Term<Bool> {
    string::eq(IdentifierText(id), "$Option") || string::eq(IdentifierText(id), "Option")
}

#[k::function(total, internal)]
pub fn IsResultTag(id: k::Term<Id>) -> k::Term<Bool> {
    string::eq(IdentifierText(id), "$Result") || string::eq(IdentifierText(id), "Result")
}

#[k::function(total, internal)]
pub fn ShapeFits(shape: k::Term<TypeShape>, value: k::Term<Value>) -> k::Term<Bool>;

k::equations! {
    for ShapeFits;
    use TypeSyntax::*;
    use TupleValueSyntax::TupleValue;
    tuple_value: (Tuple(left, right), TupleValue(first, second)) =>
        ShapeFits(left, first) && ShapeFits(right, second);
    option_value: (Optional(inner), VariantValue(tag, case, payload)) =>
        OptionValueFits(tag, case, inner, payload);
    result_value: (Result(ok, err), VariantValue(tag, case, payload)) =>
        IsResultTag(tag) && (CasePayloadFits(case, "Ok", ok, payload) ||
                            CasePayloadFits(case, "Err", err, payload));
    #[k::equation(owise)]
    invalid_shape: (_, _) => false;
}

#[k::equation]
fn scalar_shape_fits(
    annotation: LocalAnnotation,
    value: Value,
    k::term![ShapeFits(annotation, value)]: k::Term<Bool>,
) -> k::Term<Bool> {
    RecordMemberFits(annotation, value)
}

#[k::equation]
fn nominal_variant_shape_fits(
    name: Id,
    tag: Id,
    k::term![ShapeFits(name, VariantValue(tag, _, _))]: k::Term<Bool>,
) -> k::Term<Bool> {
    string::eq(IdentifierText(name), IdentifierText(tag))
}

// Record values carry their fields. The compiler checks the nominal record type.
#[k::equation]
fn nominal_record_shape_fits(
    name: Id,
    k::term![ShapeFits(name, RecordValue(_))]: k::Term<Bool>,
) -> k::Term<Bool> {
    true
}

#[k::function(total, internal)]
pub fn CasePayloadFits(
    case: k::Term<Id>,
    expected: k::Term<string::String>,
    shape: k::Term<TypeShape>,
    payload: k::Term<Value>,
) -> k::Term<Bool> {
    string::eq(IdentifierText(case), expected) && ShapeFits(shape, payload)
}

#[k::function(total, internal)]
pub fn OptionValueFits(
    tag: k::Term<Id>,
    case: k::Term<Id>,
    inner: k::Term<TypeShape>,
    payload: k::Term<Value>,
) -> k::Term<Bool>;

k::equations! {
    for OptionValueFits;
    use crate::UnitValue::Unit;
    #[k::equation(priority = 40)]
    empty_option_fits: (tag, case, _, Unit()) =>
        IsOptionTag(tag) && string::eq(IdentifierText(case), "None");
    present_option_fits: (tag, case, inner, payload) =>
        IsOptionTag(tag) && CasePayloadFits(case, "Some", inner, payload);
}

#[k::function(partial, internal)]
pub fn MatchValue(pattern: k::Term<Expr>, value: k::Term<Value>) -> k::Term<MatchResult>;

k::equations! {
    for MatchValue;
    use crate::Expression::{ConstructUnitVariant, ConstructVariant, Variable};
    use crate::UnitValue::Unit;
    use Binding::Entry;
    use MatchDecision::*;
    use StructuredExpression::{NamedFieldPattern, TupleExpression, UnitLiteral};
    use TupleValueSyntax::TupleValue;

    #[k::requires(string::ne(IdentifierText(name), "_"))]
    match_binding: (Variable(name), value) => Matched(list::item(Entry(name, value)));
    #[k::requires(string::eq(IdentifierText(name), "_"))]
    match_identifier_wildcard: (Variable(name), _) => Matched(list::empty());
    match_unit_literal: (UnitLiteral(), Unit()) => Matched(list::empty());
    #[k::requires(VariantPatternMatches(ty, tag))]
    match_unit_variant: (ConstructUnitVariant(ty, case), VariantValue(tag, case, Unit())) =>
        Matched(list::empty());
    #[k::requires(VariantPatternMatches(ty, tag))]
    match_payload_variant: (ConstructVariant(ty, case, pattern), VariantValue(tag, case, payload)) =>
        MatchValue(pattern, payload);
    #[k::requires(VariantPatternMatches(ty, tag))]
    match_record_variant: (NamedFieldPattern(ty, case, fields), VariantValue(tag, case, RecordValue(values))) =>
        MatchRecordFields(fields, values);
    match_tuple: (TupleExpression(left, right), TupleValue(first, second)) =>
        JoinMatches(MatchValue(left, first), MatchValue(right, second));
    #[k::equation(owise)]
    no_match: (_, _) => Mismatched();
}

#[k::equation]
fn match_wildcard(
    wildcard: WildcardPatternToken,
    k::term![MatchValue(wildcard, _)]: k::Term<MatchResult>,
) -> k::Term<MatchResult> {
    MatchDecision::Matched(list::empty())
}

#[k::equation]
fn match_integer_literal(
    pattern: Int,
    value: Int,
    k::term![MatchValue(pattern, value)]: k::Term<MatchResult>,
) -> k::Term<MatchResult> {
    LiteralMatch(pattern == value)
}

#[k::equation]
fn match_boolean_literal(
    pattern: Bool,
    value: Bool,
    k::term![MatchValue(pattern, value)]: k::Term<MatchResult>,
) -> k::Term<MatchResult> {
    LiteralMatch(bool::eq(pattern, value))
}

#[k::function(total, internal)]
pub fn LiteralMatch(matches: k::Term<Bool>) -> k::Term<MatchResult>;

k::equations! {
    for LiteralMatch;
    use MatchDecision::*;
    equal_literal: (true) => Matched(list::empty());
    different_literal: (false) => Mismatched();
}

#[k::function(total, internal)]
pub fn JoinMatches(left: k::Term<MatchResult>, right: k::Term<MatchResult>)
-> k::Term<MatchResult>;

k::equations! {
    for JoinMatches;
    use MatchDecision::*;
    join_bindings: (Matched(left), Matched(right)) => Matched(list::concat(left, right));
    #[k::equation(owise)]
    join_with_mismatch: (_, _) => Mismatched();
}

#[k::function(partial, internal)]
pub fn MatchRecordFields(
    fields: k::Term<MatchFields>,
    values: k::Term<Map<string::String, Value>>,
) -> k::Term<MatchResult>;

k::equations! {
    for MatchRecordFields;
    use FieldPatterns::*;
    match_final_field: (FinalField(name), values) =>
        MatchRecordField(name, RecordWitName(name), values);
    match_more_fields: (MoreFields(name, rest), values) =>
        JoinMatches(MatchRecordField(name, RecordWitName(name), values), MatchRecordFields(rest, values));
}

#[k::function(partial, internal)]
pub fn MatchRecordField(
    name: k::Term<Id>,
    field: k::Term<string::String>,
    values: k::Term<Map<string::String, Value>>,
) -> k::Term<MatchResult> {
    if map::in_keys(field, values) {
        MatchDecision::Matched(list::item(Binding::Entry(name, map::get(values, field))))
    } else {
        MatchDecision::Mismatched()
    }
}

k::rules! {
    for Expr;
    use StructuredExpression::TupleExpression;
    use TupleValueSyntax::TupleValue;
    construct_tuple: TupleExpression(left, right) => TupleValue(left, right) where left: Value, right: Value;
}

k::rules! {
    for crate::Machine;
    use crate::Control::{Restore, Trap};
    use crate::StatementSyntax::Bind;
    use crate::UnitValue::Unit;
    use Arms::*;
    use Binding::Entry;
    use MatchControl::*;
    use MatchDecision::*;
    use StructuredBlock::{LetIntegerElse, LetTuple, ScopedBlock};
    use StructuredExpression::{Match, TupleExpression, UnitLiteral};

    evaluate_unit_literal: { k: [UnitLiteral(), ..] } => { k: [Unit(), ..] };
    enter_scoped_block: { k: [ScopedBlock(body), ..], locals } => {
        k: [body, Restore(locals), ..],
    };
    bind_tuple_pattern: {
        k: [LetTuple(left, right, value, rest), ..],
    } => {
        k: [TryArm(MatchValue(TupleExpression(left, right), value), rest, Trap()), ..],
    } where value: Value;
    #[k::requires(pattern == value)]
    match_let_integer: {
        k: [LetIntegerElse(pattern, value, _, rest), ..],
    } => { k: [rest, ..] } where value: Int;
    #[k::requires(pattern != value)]
    mismatch_let_integer: {
        k: [LetIntegerElse(pattern, value, fallback, _), ..], locals,
    } => { k: [fallback, Restore(locals), ..] } where value: Int;

    start_match: { k: [Match(subject, arms), ..] } => {
        k: [SelectArm(subject, arms), ..],
    } where subject: Value;
    select_first_arm: { k: [SelectArm(subject, More(arm, rest)), ..] } => {
        k: [PrepareArm(subject, arm, SelectArm(subject, rest)), ..],
    };
    select_last_arm: { k: [SelectArm(subject, Last(arm)), ..] } => {
        k: [PrepareArm(subject, arm, Trap()), ..],
    };
    select_last_trailing_arm: { k: [SelectArm(subject, Trailing(arm)), ..] } => {
        k: [PrepareArm(subject, arm, Trap()), ..],
    };
    prepare_match_arm: { k: [PrepareArm(subject, Arm::Case(pattern, body), rest), ..] } => {
        k: [TryArm(MatchValue(pattern, subject), body, rest), ..],
    };
    use_matched_arm: { k: [TryArm(Matched(bindings), body, _), ..], locals } => {
        k: [InstallBindings(bindings, body), Restore(locals), ..],
    };
    skip_mismatched_arm: { k: [TryArm(Mismatched(), _, rest), ..] } => {
        k: [rest, ..],
    };
    #[k::requires(list::size(bindings) > 0)]
    take_pattern_binding: { k: [InstallBindings(bindings, body), ..] } => {
        k: [InstallBinding(list::get(bindings, 0), list::range(bindings, 1, 0), body), ..],
    };
    #[k::requires(list::size(bindings) == 0)]
    enter_pattern_arm: { k: [InstallBindings(bindings, body), ..] } => {
        k: [body, ..],
    };
    install_pattern_binding: { k: [InstallBinding(Entry(name, value), bindings, body), ..] } => {
        k: [Bind(name, value), InstallBindings(bindings, body), ..],
    };
    after_pattern_binding: { k: [Unit(), InstallBindings(bindings, body), ..] } => {
        k: [InstallBindings(bindings, body), ..],
    };
}
