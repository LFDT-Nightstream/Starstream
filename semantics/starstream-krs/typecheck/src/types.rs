//! Structural type unification with a separate integer constraint on inference variables.

use k::builtin::{Bool, Int, List, Map, Set, kequal, list, map, set, string};
use starstream_syntax::{Integer, IntegerType, Type};
use starstream_typed_ast::aggregate::{Field, Payload, RecordField, Variant};
use starstream_typed_ast::call::{CallTarget, DeclId, DeclKind};
use starstream_typed_ast::structural_type::StructuralType;
use starstream_typed_ast::value_type::{
    AggregateType, Members, Representation, ValueType, ValueTypes,
};

use crate::capture::CaptureUse;
use crate::schemes::{LexicalCheckState, SchemeProgress};

k::sorts! {
    TypeRef; TypeRefs; PreludeEnum; Substitution; Solution; CheckProgress; BodyWarning;
    SourceRecordField; SourceEnumVariant; SourceEnumPayload;
    impl SourceRecordField for RecordField;
}

#[k::constructors(sort = SourceRecordField, result = k::KResult, internal)]
pub enum SourceField {
    #[k::syntax("#namedSourceRecordField({label}, {name}, {fields})")]
    Record {
        label: string::String,
        name: string::String,
        fields: List<SourceRecordField>,
    },
    #[k::syntax("#tupleSourceRecordField({label}, {members}, {layout})")]
    Tuple {
        label: string::String,
        members: TypeRefs,
        layout: ValueTypes,
    },
    #[k::syntax("#enumSourceRecordField({label}, {reference}, {layout})")]
    Enum {
        label: string::String,
        reference: TypeRef,
        layout: ValueType,
    },
}

#[k::function(total, internal)]
pub fn SourceRecordFieldName(field: k::Term<SourceRecordField>) -> k::Term<string::String>;

#[k::function(total, internal)]
pub fn SourceRecordFieldType(field: k::Term<SourceRecordField>) -> k::Term<TypeRef>;

#[k::function(total, internal)]
pub fn RecordFieldLayout(fields: k::Term<List<SourceRecordField>>) -> k::Term<List<RecordField>>;

#[k::function(total)]
fn RecordFieldValue(field: k::Term<SourceRecordField>) -> k::Term<RecordField>;

k::equations! {
    for SourceRecordFieldName;
    structural_record_field_label: (Field::Named(label, _)) => label;
    declared_record_field_label: (SourceField::Record(label, _, _)) => label;
    source_tuple_field_label: (SourceField::Tuple(label, _, _)) => label;
    source_enum_field_label: (SourceField::Enum(label, _, _)) => label;
}

k::equations! {
    for SourceRecordFieldType;
    structural_record_field_type: (Field::Named(_, ty)) => Expected::Fixed(ty);
    declared_record_field_type: (SourceField::Record(_, name, fields)) => Expected::NamedRecord(name, fields);
    source_tuple_field_type: (SourceField::Tuple(_, members, _)) => Expected::Product(members);
    source_enum_field_type: (SourceField::Enum(_, reference, _)) => reference;
}

k::equations! {
    for RecordFieldLayout;
    next_source_record_field_layout: ([head, rest @ ..]) =>
        list::concat(list::item(RecordFieldValue(head)), RecordFieldLayout(rest));
    all_source_record_field_layouts: ([]) => [];
}

k::equations! {
    for RecordFieldValue;
    structural_record_field_value: (field @ Field::Named(_, _)) => field;
    nested_record_field_value: (SourceField::Record(label, _, fields)) =>
        Field::Named(label, AggregateType::Record(RecordFieldLayout(fields)));
    source_tuple_field_value: (SourceField::Tuple(label, _, layout)) =>
        Field::Named(label, AggregateType::Tuple(layout));
    source_enum_field_value: (SourceField::Enum(label, _, layout)) => Field::Named(label, layout);
}

#[k::constructors(sort = PreludeEnum, result = k::KResult, internal)]
pub enum Prelude {
    #[k::syntax("#optionScheme")]
    Option(),
    #[k::syntax("#resultScheme")]
    Result(),
}

k::sorts! {
    CheckProblem;
    StructuredProblem: CheckProblem;
    impl CheckProblem for string::String;
}

#[k::constructors(sort = StructuredProblem, result = k::KResult, internal)]
pub enum Problem {
    #[cfg(typecheck_mode = "graph")]
    #[k::syntax("#checkProblemAt({problem}, {origin})")]
    At {
        problem: CheckProblem,
        origin: starstream_typed_ast::call::SourceOrigin,
    },
    #[cfg(typecheck_mode = "graph")]
    #[k::syntax("#argumentTypeMismatch({callee}, {position})")]
    ArgumentMismatch { callee: CallTarget, position: Int },
    #[cfg(typecheck_mode = "graph")]
    #[k::syntax("#abiMethodArityMismatch({abi}, {method}, {expected}, {found})")]
    AbiMethodArity {
        abi: starstream_typed_ast::call::DeclarationId,
        method: string::String,
        expected: Int,
        found: Int,
    },
    #[cfg(typecheck_mode = "graph")]
    #[k::syntax("#abiMethodReturnMismatch({abi}, {method})")]
    AbiMethodReturn {
        abi: starstream_typed_ast::call::DeclarationId,
        method: string::String,
    },
    #[k::syntax("#unknownNamespace({name})")]
    UnknownNamespace { name: string::String },
    #[k::syntax("#ifBranchTypeMismatch")]
    IfBranchMismatch(),
    #[k::syntax("#matchArmTypeMismatch")]
    MatchArmMismatch(),
}

#[k::function(total, internal)]
pub fn ProblemReason(problem: k::Term<CheckProblem>) -> k::Term<string::String>;

#[k::equation]
fn existing_reason(
    reason: string::String,
    k::term![ProblemReason(reason)]: k::Term<string::String>,
) -> k::Term<string::String> {
    reason
}

k::equations! {
    for ProblemReason;
    namespace_reason: (Problem::UnknownNamespace(_)) => "unknown-namespace";
    if_branch_reason: (Problem::IfBranchMismatch()) => "branch-type-mismatch";
    match_arm_reason: (Problem::MatchArmMismatch()) => "match-arm-type-mismatch";
    #[cfg(typecheck_mode = "graph")]
    argument_mismatch_reason: (Problem::ArgumentMismatch(_, _)) => "call-argument-type";
    #[cfg(typecheck_mode = "graph")]
    abi_method_arity_reason: (Problem::AbiMethodArity(_, _, _, _)) => "call-argument-count";
    #[cfg(typecheck_mode = "graph")]
    abi_method_return_reason: (Problem::AbiMethodReturn(_, _)) => "return-mismatch";
    #[cfg(typecheck_mode = "graph")]
    located_reason: (Problem::At(problem, _)) => ProblemReason(problem);
}

#[k::function(total, internal)]
pub fn AttributeProblem(
    problem: k::Term<CheckProblem>,
    origin: k::Term<starstream_typed_ast::call::SourceOrigin>,
) -> k::Term<CheckProblem>;

k::equations! {
    for AttributeProblem;
    #[cfg(typecheck_mode = "graph")]
    located_problem: (problem, origin @ starstream_typed_ast::call::Origin::Span(_, _, _)) =>
        Problem::At(problem, origin);
    #[k::equation(owise)]
    unlocated_problem: (problem, _) => problem;
}

#[k::constructors(sort = SourceEnumVariant, result = k::KResult, internal)]
pub enum SourceVariant {
    #[k::syntax("#sourceEnumCase({name}, {payload})")]
    Case {
        name: string::String,
        payload: SourceEnumPayload,
    },
}

#[k::constructors(sort = SourceEnumPayload, result = k::KResult, internal)]
pub enum SourcePayload {
    #[k::syntax("#sourceEnumUnit")]
    Unit(),
    #[k::syntax("#sourceEnumTuple({members}, {layout})")]
    Tuple {
        members: TypeRefs,
        layout: ValueTypes,
    },
    #[k::syntax("#sourceEnumRecord({fields})")]
    Record { fields: List<SourceRecordField> },
}

#[k::constructors(sort = TypeRef, result = k::KResult, internal)]
pub enum Expected {
    #[k::syntax("#fixed({ty})")]
    Fixed { ty: ValueType },
    #[k::syntax("#namedRecordType({name}, {fields})")]
    NamedRecord {
        name: string::String,
        fields: List<SourceRecordField>,
    },
    #[k::syntax("#declaredEnumType({owner}, {layout}, {variants})")]
    DeclaredEnum {
        owner: starstream_typed_ast::call::DeclarationId,
        layout: ValueType,
        variants: List<SourceEnumVariant>,
    },
    #[k::syntax("#inferred({id})")]
    Inferred { id: Int },
    #[k::syntax("#product({members})")]
    Product { members: TypeRefs },
    #[k::syntax("#preludeEnum({scheme}, {arguments})")]
    PreludeEnum {
        scheme: PreludeEnum,
        arguments: TypeRefs,
    },
}

#[k::constructors(sort = TypeRefs, result = k::KResult, internal)]
pub enum RefMembers {
    #[k::syntax("#typeMember({head}, {rest})")]
    More { head: TypeRef, rest: TypeRefs },
    #[k::syntax("#endTypeMembers")]
    End(),
}

#[k::constructors(sort = Substitution, result = k::KResult, internal)]
pub enum Types {
    #[k::syntax("#substitution({bindings}, {integers})")]
    Substitution {
        bindings: Map<Int, TypeRef>,
        integers: Set<Int>,
    },
}

#[k::constructors(sort = BodyWarning, result = k::KResult, internal)]
pub enum Warning {
    #[k::syntax("#unnecessaryDisclosure({site})")]
    UnnecessaryDisclosure { site: Int },
    #[k::syntax("#warningAt({warning}, {origin})")]
    At {
        warning: BodyWarning,
        origin: starstream_typed_ast::call::SourceOrigin,
    },
}

#[k::function(total, internal)]
pub fn AttributeWarning(
    warning: k::Term<BodyWarning>,
    origin: k::Term<starstream_typed_ast::call::SourceOrigin>,
) -> k::Term<BodyWarning>;

k::equations! {
    for AttributeWarning;
    #[cfg(typecheck_mode = "graph")]
    located_warning: (warning, origin @ starstream_typed_ast::call::Origin::Span(_, _, _)) =>
        Warning::At(warning, origin);
    #[k::equation(owise)]
    unlocated_warning: (warning, _) => warning;
}

#[k::constructors(sort = CheckProgress, result = k::KResult, internal)]
pub enum Progress {
    #[k::syntax("#bodyCheckProgress({used_narrowings}, {warnings}, {captures}, {lexical_schemes})")]
    Body {
        used_narrowings: Set<Int>,
        warnings: List<BodyWarning>,
        captures: Map<Int, List<CaptureUse>>,
        lexical_schemes: LexicalCheckState,
    },
}

#[k::constructors(sort = Solution, result = k::KResult, internal)]
pub enum Solved {
    #[k::syntax("#solved({types}, {progress})")]
    Yes {
        types: Substitution,
        progress: CheckProgress,
    },
    #[k::syntax("#typeError({reason}, {progress})")]
    Error {
        reason: CheckProblem,
        progress: CheckProgress,
    },
}

#[k::function(total, internal)]
pub fn Empty() -> k::Term<Solution> {
    Solved::Yes(
        Types::Substitution(map::empty(), set::empty()),
        Progress::Body(
            set::empty(),
            [],
            map::empty(),
            SchemeProgress::Active(map::empty(), [], []),
        ),
    )
}

#[k::function(total, internal)]
pub fn ClassifyMismatch(
    before: k::Term<Solution>,
    after: k::Term<Solution>,
    family: k::Term<string::String>,
) -> k::Term<Solution>;

k::equations! {
    for ClassifyMismatch;
    prior_failure: (Solved::Error(reason, progress), _, _) => Solved::Error(reason, progress);
    compatible_types: (Solved::Yes(_, _), after @ Solved::Yes(_, _), _) => after;
}

#[k::equation]
fn preserve_structured_problem(
    problem: StructuredProblem,
    progress: CheckProgress,
    k::term![ClassifyMismatch(
        Solved::Yes(_, _),
        Solved::Error(problem, progress),
        _
    )]: k::Term<Solution>,
) -> k::Term<Solution> {
    Solved::Error(problem, progress)
}

#[k::equation]
fn contextual_mismatch(
    reason: string::String,
    progress: CheckProgress,
    family: string::String,
    k::term![ClassifyMismatch(
        Solved::Yes(_, _),
        Solved::Error(reason, progress),
        family
    )]: k::Term<Solution>,
) -> k::Term<Solution> {
    Solved::Error(
        kequal::ite(string::eq(reason, "type-mismatch"), family, reason),
        progress,
    )
}

#[k::function(partial, internal)]
pub fn JoinControlTypes(
    left: k::Term<TypeRef>,
    right: k::Term<TypeRef>,
    problem: k::Term<CheckProblem>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(total, internal)]
pub fn SetJoinProblem(
    solution: k::Term<Solution>,
    problem: k::Term<CheckProblem>,
) -> k::Term<Solution>;

k::equations! {
    for JoinControlTypes;
    previous_problem: (_, _, _, Solved::Error(reason, progress)) => Solved::Error(reason, progress);
    join_inferred_types: (left, right, problem, solution @ Solved::Yes(_, _)) =>
        SetJoinProblem(Equate(left, right, solution), problem);
}

k::equations! {
    for SetJoinProblem;
    branch_type_conflict: (Solved::Error(_, progress), problem) => Solved::Error(problem, progress);
    common_branch_type: (solution @ Solved::Yes(_, _), _) => solution;
}

#[k::function(partial, internal)]
pub fn Walk(ty: k::Term<TypeRef>, bindings: k::Term<Map<Int, TypeRef>>) -> k::Term<TypeRef>;

#[k::function(partial, internal)]
pub fn Shape(members: k::Term<ValueTypes>) -> k::Term<TypeRefs>;

#[k::function(total, internal)]
pub fn PreludeOptionType(payload: k::Term<ValueType>) -> k::Term<ValueType> {
    AggregateType::Enum(
        Representation::Option(),
        list::concat(
            list::item(Variant::Case("None", Payload::Unit())),
            list::item(Variant::Case(
                "Some",
                Payload::Tuple(Members::More(payload, Members::End())),
            )),
        ),
    )
}

#[k::function(total, internal)]
pub fn PreludeResultType(ok: k::Term<ValueType>, err: k::Term<ValueType>) -> k::Term<ValueType> {
    AggregateType::Enum(
        Representation::Result(),
        [
            Variant::Case("Ok", Payload::Tuple(Members::More(ok, Members::End()))),
            Variant::Case("Err", Payload::Tuple(Members::More(err, Members::End()))),
        ],
    )
}

k::equations! {
    for Walk;
    use Expected::*;
    #[k::requires(map::in_keys(id, bindings))]
    linked_variable: (Inferred(id), bindings) => Walk(map::get(bindings, id), bindings);
    #[k::requires(!map::in_keys(id, bindings))]
    unbound_variable: (Inferred(id), bindings) => Inferred(id);
    annotated_product: (Fixed(AggregateType::Tuple(members)), _) => Product(Shape(members));
    annotated_builtin_option: (Fixed(ty @ AggregateType::Enum(Representation::Option(), _)), _) => PreludeShape(ty);
    annotated_builtin_result: (Fixed(ty @ AggregateType::Enum(Representation::Result(), _)), _) => PreludeShape(ty);
    already_a_product: (Product(members), _) => Product(members);
    #[k::equation(owise)]
    concrete_type: (ty, _) => ty;
}

#[k::function(total, internal)]
pub fn PreludeShape(ty: k::Term<ValueType>) -> k::Term<TypeRef>;

k::equations! {
    for PreludeShape;
    use Expected::*;
    option_shape: (AggregateType::Enum(_, [
        Variant::Case("None", Payload::Unit()),
        Variant::Case("Some", Payload::Tuple(Members::More(payload, Members::End()))),
    ])) => Expected::PreludeEnum(Prelude::Option(), RefMembers::More(Fixed(payload), RefMembers::End()));
    result_shape: (AggregateType::Enum(_, [
        Variant::Case("Ok", Payload::Tuple(Members::More(ok, Members::End()))),
        Variant::Case("Err", Payload::Tuple(Members::More(err, Members::End()))),
    ])) => Expected::PreludeEnum(Prelude::Result(),
        RefMembers::More(Fixed(ok), RefMembers::More(Fixed(err), RefMembers::End())));
    #[k::equation(owise)]
    other_shape: (ty) => Expected::Fixed(ty);
}

k::equations! {
    for Shape;
    annotated_member: (Members::More(head, rest)) => RefMembers::More(Expected::Fixed(head), Shape(rest));
    all_annotated_members: (Members::End()) => RefMembers::End();
}

#[k::function(partial, internal)]
pub fn RequireInteger(ty: k::Term<TypeRef>, solution: k::Term<Solution>) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn MarkInteger(
    ty: k::Term<TypeRef>,
    types: k::Term<Substitution>,
    used: k::Term<CheckProgress>,
) -> k::Term<Solution>;

k::equations! {
    for RequireInteger;
    preserve_constraint_error: (_, Solved::Error(reason, progress)) => Solved::Error(reason, progress);
    require_integer_type: (ty, Solved::Yes(Types::Substitution(bindings, integers), used)) =>
        MarkInteger(Walk(ty, bindings), Types::Substitution(bindings, integers), used);
}

k::equations! {
    for MarkInteger;
    mark_variable_integer: (Expected::Inferred(id), Types::Substitution(bindings, integers), used) =>
        Solved::Yes(Types::Substitution(bindings, set::union(integers, set::item(id))), used);
    #[k::equation(owise)]
    non_integer_type: (_, _, progress) => Solved::Error("type-mismatch", progress);
}

#[k::equation]
fn confirm_integer(
    width: IntegerType,
    types: Substitution,
    used: CheckProgress,
    k::term![MarkInteger(Expected::Fixed(width), types, used)]: k::Term<Solution>,
) -> k::Term<Solution> {
    Solved::Yes(types, used)
}

#[k::function(partial, internal)]
pub fn EquateIntegerOperands(
    left: k::Term<TypeRef>,
    right: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(total)]
fn IntegerLike(ty: k::Term<TypeRef>, integers: k::Term<Set<Int>>) -> k::Term<Bool>;

k::equations! {
    for IntegerLike;
    constrained_integer: (Expected::Inferred(id), integers) => set::contains(id, integers);
    #[k::equation(owise)]
    other_integer_candidate: (_, _) => false;
}

#[k::equation]
fn fixed_integer_operand(
    width: IntegerType,
    k::term![IntegerLike(Expected::Fixed(width), _)]: k::Term<Bool>,
) -> k::Term<Bool> {
    true
}

k::equations! {
    for EquateIntegerOperands;
    earlier_operand_error: (_, _, error @ Solved::Error(_, _)) => error;
    // Each operand must already be integral before the operator can unify widths.
    #[k::requires(IntegerLike(Walk(left, bindings), integers) && IntegerLike(Walk(right, bindings), integers))]
    unify_integer_operands: (left, right, collected @ Solved::Yes(Types::Substitution(bindings, integers), _)) =>
        ClassifyMismatch(collected, Equate(left, right, collected), "binary-operand-mismatch");
    #[k::equation(owise)]
    invalid_integer_operands: (_, _, Solved::Yes(_, progress)) => Solved::Error("binary-operand-mismatch", progress);
}

#[k::function(partial, internal)]
pub fn RequireComparable(ty: k::Term<TypeRef>, solution: k::Term<Solution>) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn CompareType(
    ty: k::Term<TypeRef>,
    types: k::Term<Substitution>,
    used: k::Term<CheckProgress>,
) -> k::Term<Solution>;

k::equations! {
    for RequireComparable;
    preserve_equality_error: (_, Solved::Error(reason, progress)) => Solved::Error(reason, progress);
    check_primitive_equality: (ty, Solved::Yes(Types::Substitution(bindings, integers), used)) =>
        CompareType(Walk(ty, bindings), Types::Substitution(bindings, integers), used);
}

k::equations! {
    for CompareType;
    boolean_equality: (Expected::Fixed(Type::Bool()), types, used) => Solved::Yes(types, used);
    #[k::equation(owise)]
    integer_equality: (ty, types, used) => MarkInteger(ty, types, used);
}

#[k::function(partial, internal)]
pub fn Equate(
    left: k::Term<TypeRef>,
    right: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(total, internal)]
pub fn IsResourceUpcast(actual: k::Term<ValueType>, target: k::Term<ValueType>) -> k::Term<Bool>;

k::equations! {
    for IsResourceUpcast;
    erase_utxo: (AggregateType::Resource(DeclId::Declared(_, DeclKind::Utxo(), _)), AggregateType::AnyUtxo()) => true;
    erase_token: (AggregateType::ConcreteToken(_), AggregateType::AnyToken()) => true;
    #[k::equation(owise)]
    other_resource_cast: (_, _) => false;
}

#[k::function(partial, internal)]
pub fn CheckResourceCoercion(
    actual: k::Term<TypeRef>,
    target: k::Term<ValueType>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckResourceCoercion;
    #[k::requires(IsResourceUpcast(Resolved(actual, types), target))]
    allowed_resource_upcast: (actual, target, Solved::Yes(types, used)) => Solved::Yes(types, used);
    #[k::equation(owise)]
    check_matching_type: (actual, target, solution) => Equate(actual, Expected::Fixed(target), solution);
}

#[k::function(partial, internal)]
pub fn Unify(
    left: k::Term<TypeRef>,
    right: k::Term<TypeRef>,
    types: k::Term<Substitution>,
    used: k::Term<CheckProgress>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn UnifyMembers(
    left: k::Term<TypeRefs>,
    right: k::Term<TypeRefs>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for Equate;
    preserve_type_error: (_, _, Solved::Error(reason, progress)) => Solved::Error(reason, progress);
    equate_representatives: (left, right, Solved::Yes(Types::Substitution(bindings, integers), used)) =>
        Unify(Walk(left, bindings), Walk(right, bindings), Types::Substitution(bindings, integers), used);
}

k::equations! {
    for Unify;
    use Expected::*;
    #[k::requires(left == right)]
    equal_variables: (Inferred(left), Inferred(right), types, used) => Solved::Yes(types, used);
    #[k::requires(left != right)]
    link_distinct_variables: (Inferred(left), Inferred(right), types, used) => Bind(left, Inferred(right), types, used);
    bind_primitive_left: (Inferred(id), Fixed(ty), types, used) => Bind(id, Fixed(ty), types, used);
    bind_primitive_right: (Fixed(ty), Inferred(id), types, used) => Bind(id, Fixed(ty), types, used);
    bind_named_record_left: (Inferred(id), ty @ NamedRecord(_, _), types, used) => Bind(id, ty, types, used);
    bind_named_record_right: (ty @ NamedRecord(_, _), Inferred(id), types, used) => Bind(id, ty, types, used);
    named_record_with_fixed_left: (NamedRecord(_, fields), Fixed(ty), types, used) =>
        Unify(Fixed(AggregateType::Record(RecordFieldLayout(fields))), Fixed(ty), types, used);
    named_record_with_fixed_right: (Fixed(ty), NamedRecord(_, fields), types, used) =>
        Unify(Fixed(ty), Fixed(AggregateType::Record(RecordFieldLayout(fields))), types, used);
    unify_named_records_structurally: (NamedRecord(_, left), NamedRecord(_, right), types, used) =>
        Unify(Fixed(AggregateType::Record(RecordFieldLayout(left))), Fixed(AggregateType::Record(RecordFieldLayout(right))), types, used);
    bind_declared_enum_left: (Inferred(id), ty @ DeclaredEnum(_, _, _), types, used) => Bind(id, ty, types, used);
    bind_declared_enum_right: (ty @ DeclaredEnum(_, _, _), Inferred(id), types, used) => Bind(id, ty, types, used);
    declared_enum_with_fixed_left: (DeclaredEnum(_, shape, _), Fixed(ty), types, used) =>
        Unify(Fixed(shape), Fixed(ty), types, used);
    declared_enum_with_fixed_right: (Fixed(ty), DeclaredEnum(_, shape, _), types, used) =>
        Unify(Fixed(ty), Fixed(shape), types, used);
    compatible_declared_enums: (DeclaredEnum(_, left, _), DeclaredEnum(_, right, _), types, used) =>
        Unify(Fixed(left), Fixed(right), types, used);
    bind_product_left: (Inferred(id), Product(members), types, used) => Bind(id, Product(members), types, used);
    bind_product_right: (Product(members), Inferred(id), types, used) => Bind(id, Product(members), types, used);
    bind_prelude_enum_left: (Inferred(id), ty @ PreludeEnum(_, _), types, used) => Bind(id, ty, types, used);
    bind_prelude_enum_right: (ty @ PreludeEnum(_, _), Inferred(id), types, used) => Bind(id, ty, types, used);
    #[k::requires(kequal::eq(StructuralType(left), StructuralType(right)))]
    equal_fixed_shapes: (Fixed(left), Fixed(right), types, used) => Solved::Yes(types, used);
    builtin_left: (left @ PreludeEnum(_, _), Fixed(right), types, used) =>
        UnifyWithPreludeShape(left, PreludeShape(right), types, used);
    builtin_right: (Fixed(left), right @ PreludeEnum(_, _), types, used) =>
        UnifyWithPreludeShape(right, PreludeShape(left), types, used);
    builtin_against_declared_left: (left @ PreludeEnum(_, _), DeclaredEnum(_, layout, _), types, used) =>
        UnifyWithPreludeShape(left, PreludeShape(layout), types, used);
    builtin_against_declared_right: (DeclaredEnum(_, layout, _), right @ PreludeEnum(_, _), types, used) =>
        UnifyWithPreludeShape(right, PreludeShape(layout), types, used);
    equal_products: (Product(left), Product(right), types, used) => UnifyMembers(left, right, Solved::Yes(types, used));
    #[k::requires(kequal::eq(left_scheme, right_scheme))]
    equal_prelude_enum_shapes: (PreludeEnum(left_scheme, left), PreludeEnum(right_scheme, right), types, used) =>
        UnifyMembers(left, right, Solved::Yes(types, used));
    #[k::equation(owise)]
    incompatible_type_shapes: (_, _, _, progress) => Solved::Error("type-mismatch", progress);
}

#[k::function(partial)]
fn UnifyWithPreludeShape(
    builtin: k::Term<TypeRef>,
    shape: k::Term<TypeRef>,
    types: k::Term<Substitution>,
    used: k::Term<CheckProgress>,
) -> k::Term<Solution>;

k::equations! {
    for UnifyWithPreludeShape;
    matching_prelude_layout: (builtin, shape @ Expected::PreludeEnum(_, _), types, used) =>
        Unify(builtin, shape, types, used);
    #[k::equation(owise)]
    incompatible_prelude_layout: (_, _, _, used) => Solved::Error("type-mismatch", used);
}

k::equations! {
    for UnifyMembers;
    use RefMembers::*;
    unify_members: (More(left, left_rest), More(right, right_rest), solution) =>
        UnifyMembers(left_rest, right_rest, Equate(left, right, solution));
    same_arity: (End(), End(), solution) => solution;
    #[k::equation(owise)]
    different_arity: (_, _, solution) => crate::plan::WithError(solution, "type-mismatch");
}

#[k::function(partial, internal)]
pub fn Bind(
    id: k::Term<Int>,
    ty: k::Term<TypeRef>,
    types: k::Term<Substitution>,
    used: k::Term<CheckProgress>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn Store(
    id: k::Term<Int>,
    ty: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn Occurs(
    id: k::Term<Int>,
    ty: k::Term<TypeRef>,
    bindings: k::Term<Map<Int, TypeRef>>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn OccursInMembers(
    id: k::Term<Int>,
    members: k::Term<TypeRefs>,
    bindings: k::Term<Map<Int, TypeRef>>,
) -> k::Term<Bool>;

k::equations! {
    for Bind;
    use Types::Substitution;
    #[k::requires(set::contains(id, integers))]
    bind_integer_variable: (id, ty, Substitution(bindings, integers), used) =>
        Store(id, ty, MarkInteger(ty, Substitution(bindings, integers), used));
    #[k::requires(!set::contains(id, integers))]
    bind_unrestricted_variable: (id, ty, Substitution(bindings, integers), used) =>
        Store(id, ty, Solved::Yes(Substitution(bindings, integers), used));
}

k::equations! {
    for Store;
    use Types::Substitution;
    do_not_bind_invalid_type: (_, _, Solved::Error(reason, progress)) => Solved::Error(reason, progress);
    #[k::requires(Occurs(id, ty, bindings))]
    reject_recursive_type: (id, ty, Solved::Yes(Substitution(bindings, _), progress)) =>
        Solved::Error("type-mismatch", progress);
    #[k::equation(owise)]
    record_type: (id, ty, Solved::Yes(Substitution(bindings, integers), used)) =>
        Solved::Yes(Substitution(map::update(bindings, id, ty), integers), used);
}

k::equations! {
    for Occurs;
    use Expected::*;
    no_variable_in_primitive: (_, Fixed(_), _) => false;
    no_variable_in_named_record: (_, NamedRecord(_, _), _) => false;
    no_variable_in_declared_enum: (_, DeclaredEnum(_, _, _), _) => false;
    check_product_members: (id, Product(members), bindings) => OccursInMembers(id, members, bindings);
    check_prelude_enum_arguments: (id, PreludeEnum(_, arguments), bindings) =>
        OccursInMembers(id, arguments, bindings);
    #[k::requires(map::in_keys(other, bindings))]
    follow_bound_type: (id, Inferred(other), bindings) => Occurs(id, map::get(bindings, other), bindings);
    #[k::requires(!map::in_keys(other, bindings))]
    compare_variable: (id, Inferred(other), bindings) => id == other;
}

#[k::function(partial)]
fn OrOccursInMembers(
    found: k::Term<Bool>,
    id: k::Term<Int>,
    rest: k::Term<TypeRefs>,
    bindings: k::Term<Map<Int, TypeRef>>,
) -> k::Term<Bool>;

k::equations! {
    for OrOccursInMembers;
    found_in_member: (true, _, _, _) => true;
    check_remaining_members: (false, id, rest, bindings) => OccursInMembers(id, rest, bindings);
}

k::equations! {
    for OccursInMembers;
    find_variable: (id, RefMembers::More(head, rest), bindings) =>
        OrOccursInMembers(Occurs(id, head, bindings), id, rest, bindings);
    no_more_members: (_, RefMembers::End(), _) => false;
}

#[k::function(partial, internal)]
pub fn Resolved(ty: k::Term<TypeRef>, types: k::Term<Substitution>) -> k::Term<ValueType>;

#[k::function(partial, internal)]
pub fn Reify(ty: k::Term<TypeRef>, types: k::Term<Substitution>) -> k::Term<ValueType>;

#[k::function(partial, internal)]
pub fn ResolvedMembers(
    members: k::Term<TypeRefs>,
    types: k::Term<Substitution>,
) -> k::Term<ValueTypes>;

k::equations! {
    for Resolved;
    resolve_outer_type: (ty, Types::Substitution(bindings, integers)) =>
        Reify(Walk(ty, bindings), Types::Substitution(bindings, integers));
}

k::equations! {
    for Reify;
    ground_primitive: (Expected::Fixed(ty), _) => ty;
    ground_declared_enum: (Expected::DeclaredEnum(_, layout, _), _) => layout;
    reify_named_record_shape: (Expected::NamedRecord(_, fields), _) => AggregateType::Record(RecordFieldLayout(fields));
    ground_tuple: (Expected::Product(members), types) => AggregateType::Tuple(ResolvedMembers(members, types));
    ground_option: (Expected::PreludeEnum(Prelude::Option(), RefMembers::More(payload, RefMembers::End())), types) =>
        PreludeOptionType(Resolved(payload, types));
    ground_result: (Expected::PreludeEnum(Prelude::Result(),
            RefMembers::More(ok, RefMembers::More(err, RefMembers::End()))), types) =>
        PreludeResultType(Resolved(ok, types), Resolved(err, types));
    #[k::requires(set::contains(id, integers))]
    default_integer_only: (Expected::Inferred(id), Types::Substitution(_, integers)) => Integer::I64();
    #[k::requires(!set::contains(id, integers))]
    remaining_variable: (Expected::Inferred(id), Types::Substitution(_, integers)) => AggregateType::Variable(id);
}

k::equations! {
    for ResolvedMembers;
    ground_each_member: (RefMembers::More(head, rest), types) =>
        Members::More(Resolved(head, types), ResolvedMembers(rest, types));
    all_members_grounded: (RefMembers::End(), _) => Members::End();
}
