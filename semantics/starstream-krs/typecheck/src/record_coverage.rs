//! Check source match coverage with correlated constructor and payload rows.

use crate::control::{ArmPlan, PlannedArm};
use crate::pattern_coverage::{Discriminant, Path, PatternPath, Test};
use crate::plan::{Pending, WithError};
use crate::product::{ExtractProductTests, ProductTest, ProductTests};
use crate::product_coverage::ProductDiscriminants;
use crate::qualified::VariantParameterTypes;
use crate::schemes::ZonkType;
use crate::types::{
    Expected, Prelude, RefMembers, Resolved, Shape, Solution, Solved, SourceEnumPayload, SourceEnumVariant, SourcePayload,
    SourceRecordField, SourceRecordFieldType, SourceVariant, Substitution, TypeRef, TypeRefs, Types, Walk,
};
use crate::variants::{FieldSlot, PlannedVariantBinding};
use k::builtin::{Bool, Int, List, Map, Set, kequal, list, map, set, string};
use starstream_syntax::Type;
use starstream_typed_ast::aggregate::{EnumVariant, Payload, Variant};
use starstream_typed_ast::value_type::{AggregateType, ValueType};

k::sorts! { RecordMatchTests; CoveragePattern; CoverageRow; CoverageHead; }

#[k::constructors(sort = RecordMatchTests, result = k::KResult, internal)]
pub enum RecordTests {
    #[k::syntax("#recordMatchTests({projection}, {fields})")]
    Case { projection: ProductTests, fields: List<PlannedVariantBinding> },
}

#[k::constructors(sort = CoveragePattern, result = k::KResult, internal)]
pub enum RowPattern {
    #[k::syntax("#recordCoverageAny")]
    Any(),
    #[k::syntax("#recordCoveragePattern({head}, {fields})")]
    Pattern { head: CoverageHead, fields: List<CoveragePattern> },
}

#[k::constructors(sort = CoverageHead, result = k::KResult, internal)]
pub enum ColumnHead {
    #[k::syntax("#recordCoverageName({name})")]
    Record { name: string::String },
    #[k::syntax("#coverageEnumTag({index})")]
    EnumTag { index: Int },
    #[k::syntax("#recordCoverageTuple")]
    Tuple(),
    #[k::syntax("#coverageUnit")]
    Unit(),
    #[k::syntax("#recordCoverageBoolean({value})")]
    Boolean { value: Bool },
    #[k::syntax("#recordCoverageInteger({value})")]
    Integer { value: Int },
}

#[k::constructors(sort = CoverageRow, result = k::KResult, internal)]
pub enum Matrix {
    #[k::syntax("#recordCoverageRow({patterns})")]
    Row { patterns: List<CoveragePattern> },
}

#[k::function(partial, internal)]
pub fn HasNestedRecordCase(arms: k::Term<ArmPlan>) -> k::Term<Bool>;

k::equations! {
    for HasNestedRecordCase;
    find_written_record_case: (PlannedArm::Record(_, _, _, RecordTests::Case(_, fields), _, rest)) =>
        HasWrittenRecordField(fields) || HasNestedRecordCase(rest);
    find_record_case_after_default: (PlannedArm::CatchAll(_, rest)) => HasNestedRecordCase(rest);
    #[k::equation(owise)]
    no_written_record_case: (_) => false;
}

#[k::function(partial)]
fn HasWrittenRecordField(fields: k::Term<List<PlannedVariantBinding>>) -> k::Term<Bool>;

k::equations! {
    for HasWrittenRecordField;
    has_named_record_field: ([FieldSlot::RecordProduct(_, _, _, _), ..]) => true;
    has_written_record_in_tuple: ([FieldSlot::Product(_, _, children), rest @ ..]) =>
        HasWrittenRecordField(children) || HasWrittenRecordField(rest);
    no_nested_record_fields: ([]) => false;
    #[k::equation(owise)]
    inspect_remaining_record_fields: ([_, rest @ ..]) => HasWrittenRecordField(rest);
}

// Only arms whose typed slots can be expressed as one matrix row enter this path.
#[k::function(partial, internal)]
pub fn CanCheckEnumRecordCoverage(subject: k::Term<TypeRef>, arms: k::Term<ArmPlan>) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn SolvedCoverageSubject(ty: k::Term<TypeRef>, types: k::Term<Substitution>) -> k::Term<TypeRef>;

k::equations! {
    for SolvedCoverageSubject;
    solve_coverage_columns: (ty, types @ Types::Substitution(bindings, _)) =>
        ZonkType(Walk(ty, bindings), types);
}

#[k::function(partial)]
fn CanBuildEnumRecordRows(arms: k::Term<ArmPlan>, variants: k::Term<List<SourceEnumVariant>>) -> k::Term<Bool>;

#[k::function(partial)]
fn CanBuildEnumRecordRow(fields: k::Term<List<PlannedVariantBinding>>, columns: k::Term<List<TypeRef>>) -> k::Term<Bool> {
    CanBuildRecordFields(InferCoverageFieldLayouts(fields, columns))
}

// Inferred prelude payload binders retain their projection variable in the plan.
// The matrix is reached after shape checking and uses the subject's actual columns.
#[k::function(partial)]
fn InferCoverageFieldLayouts(
    fields: k::Term<List<PlannedVariantBinding>>, columns: k::Term<List<TypeRef>>,
) -> k::Term<List<PlannedVariantBinding>>;

#[k::function(partial)]
fn CoverageTupleField(
    shape: k::Term<ValueType>, field: k::Term<PlannedVariantBinding>,
) -> k::Term<PlannedVariantBinding>;

k::equations! {
    for InferCoverageFieldLayouts;
    #[k::requires(index >= 0 && index < list::size(columns))]
    known_inferred_tuple_column: ([field @ FieldSlot::ProjectedProduct(index, _, Expected::Inferred(_), _), rest @ ..], columns) =>
        list::concat(list::item(CoverageTupleField(Resolved(list::get(columns, index),
            Types::Substitution(map::empty(), set::empty())), field)), InferCoverageFieldLayouts(rest, columns));
    no_more_coverage_fields: ([], _) => [];
    #[k::equation(owise)]
    keep_other_coverage_field: ([field, rest @ ..], columns) =>
        list::concat(list::item(field), InferCoverageFieldLayouts(rest, columns));
}

k::equations! {
    for CoverageTupleField;
    usable_tuple_layout: (shape @ AggregateType::Tuple(_), FieldSlot::ProjectedProduct(index, slot, _, steps)) =>
        FieldSlot::ProjectedProduct(index, slot, Expected::Fixed(shape), steps);
    #[k::equation(owise)]
    keep_unsolved_projection: (_, field) => field;
}

#[k::function(partial)]
fn CanBuildRecordFields(fields: k::Term<List<PlannedVariantBinding>>) -> k::Term<Bool>;

k::equations! {
    for CanCheckEnumRecordCoverage;
    declared_enum_record_columns: (Expected::DeclaredEnum(_, _, variants), arms) => CanBuildEnumRecordRows(arms, variants);
    source_prelude_record_columns: (subject @ Expected::PreludeEnum(_, _), arms) =>
        CanBuildEnumRecordRows(arms, SourcePreludeVariants(subject));
    fixed_enum_record_columns: (Expected::Fixed(AggregateType::Enum(_, variants)), arms) =>
        CanBuildEnumRecordRows(arms, StructuralEnumVariants(variants));
    #[k::equation(owise)]
    unavailable_enum_record_columns: (_, _) => false;
}

k::equations! {
    for CanBuildEnumRecordRows;
    #[k::requires(index >= 0 && index < list::size(variants))]
    representable_enum_row: (PlannedArm::Variant(_, _, index, fields, _, rest, _), variants) =>
        CheckRemainingEnumRecordRows(CanBuildEnumRecordRow(fields, EnumTagColumnTypes(variants, index)), rest, variants);
    representable_enum_default: (PlannedArm::CatchAll(_, rest), variants) => CanBuildEnumRecordRows(rest, variants);
    no_more_enum_rows: (PlannedArm::End(), _) => true;
    #[k::equation(owise)]
    unrepresentable_enum_row: (_, _) => false;
}

#[k::function(partial)]
fn CheckRemainingEnumRecordRows(
    available: k::Term<Bool>, arms: k::Term<ArmPlan>, variants: k::Term<List<SourceEnumVariant>>,
) -> k::Term<Bool>;

k::equations! {
    for CheckRemainingEnumRecordRows;
    remaining_enum_rows: (true, arms, variants) => CanBuildEnumRecordRows(arms, variants);
    unsupported_enum_row_fields: (false, _, _) => false;
}

k::equations! {
    for CanBuildRecordFields;
    representable_projected_record: ([FieldSlot::ProjectedRecord(_, _, Expected::Fixed(AggregateType::Record(_)), _, children, _), rest @ ..]) =>
        CanBuildRecordFields(children) && CanBuildRecordFields(rest);
    representable_direct_record: ([FieldSlot::RecordProduct(_, Expected::Fixed(AggregateType::Record(_)), _, children), rest @ ..]) =>
        CanBuildRecordFields(children) && CanBuildRecordFields(rest);
    representable_record_tuple: ([FieldSlot::Product(_, Expected::Fixed(AggregateType::Tuple(_)), children), rest @ ..]) =>
        CanBuildRecordFields(children) && CanBuildRecordFields(rest);
    representable_nested_enum: ([FieldSlot::Nested(_, Expected::Fixed(AggregateType::Enum(_, variants)), tag, _, children), rest @ ..]) =>
        CanBuildNestedEnumField(variants, tag, children, rest);
    representable_closed_tuple: ([FieldSlot::ProjectedTuple(_, _, Expected::Fixed(AggregateType::Tuple(_)), children, _), rest @ ..]) =>
        CanBuildRecordFields(children) && CanBuildRecordFields(rest);
    representable_projected_tuple: ([FieldSlot::ProjectedProduct(_, _, Expected::Fixed(AggregateType::Tuple(_)), steps), rest @ ..]) =>
        CanIndexTupleTests(ExtractProductTests(steps, ProductTest::End())) && CanBuildRecordFields(rest);
    representable_unit: ([FieldSlot::UnitConstraint(_, Expected::Fixed(AggregateType::Unit())), rest @ ..]) =>
        CanBuildRecordFields(rest);
    representable_record_boolean: ([FieldSlot::Boolean(_, _, _, _), rest @ ..]) => CanBuildRecordFields(rest);
    representable_record_integer: ([FieldSlot::Integer(_, _, _, Pending::Number(_, _)), rest @ ..]) => CanBuildRecordFields(rest);
    representable_record_binding: ([FieldSlot::Field(_, _, _), rest @ ..]) => CanBuildRecordFields(rest);
    no_more_record_fields: ([]) => true;
    #[k::equation(owise)]
    unrepresentable_record_field: (_) => false;
}

#[k::function(partial)]
fn CanBuildNestedEnumField(
    variants: k::Term<List<EnumVariant>>, tag: k::Term<Int>,
    children: k::Term<List<PlannedVariantBinding>>, rest: k::Term<List<PlannedVariantBinding>>,
) -> k::Term<Bool>;

k::equations! {
    for CanBuildNestedEnumField;
    #[k::requires(tag >= 0 && tag < list::size(variants))]
    recognized_nested_enum_tag: (variants, tag, children, rest) =>
        CanBuildRecordFields(children) && CanBuildRecordFields(rest);
    #[k::equation(owise)]
    invalid_nested_enum_tag: (_, _, _, _) => false;
}

// The checked binding layout only determines padding. Written record names
// and their usefulness are checked against the actual subject's TypeRef.
#[k::function(partial)]
fn NestedRowArity(variant: k::Term<EnumVariant>) -> k::Term<Int>;

k::equations! {
    for NestedRowArity;
    nested_unit_payload_arity: (Variant::Case(_, Payload::Unit())) => 0;
    nested_positional_payload_arity: (Variant::Case(_, Payload::Tuple(members))) =>
        list::size(VariantParameterTypes(members));
    nested_named_payload_arity: (Variant::Case(_, Payload::Record(fields))) => list::size(fields);
}

#[k::function(partial)]
fn EnumRecordPattern(
    index: k::Term<Int>, fields: k::Term<List<PlannedVariantBinding>>, variants: k::Term<List<SourceEnumVariant>>,
) -> k::Term<CoveragePattern> {
    let columns = EnumTagColumnTypes(variants, index);
    RowPattern::Pattern(ColumnHead::EnumTag(index),
        RecordRowFields(InferCoverageFieldLayouts(fields, columns), list::size(columns)))
}

#[k::function(partial, internal)]
pub fn CheckRecordBindingCoverage(
    subject: k::Term<TypeRef>, written: k::Term<string::String>, fields: k::Term<List<PlannedVariantBinding>>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckRecordBindingCoverage;
    earlier_record_binding_failure: (_, _, _, solution @ Solved::Error(_, _)) => solution;
    check_solved_record_binding: (subject, written, fields, solution @ Solved::Yes(Types::Substitution(bindings, _), _)) =>
        CheckRecordBindingOrigin(Walk(subject, bindings), written, fields, solution);
}

#[k::function(partial)]
fn CheckRecordBindingOrigin(
    subject: k::Term<TypeRef>, written: k::Term<string::String>, fields: k::Term<List<PlannedVariantBinding>>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckRecordBindingOrigin;
    #[k::requires(string::ne(written, declared))]
    foreign_record_binding: (Expected::NamedRecord(declared, _), written, _, solution) =>
        WithError(solution, "refutable-let-pattern");
    #[k::requires(string::eq(written, declared))]
    #[k::requires(CanBuildRecordFields(fields))]
    source_record_binding: (subject @ Expected::NamedRecord(declared, members), written, fields, solution) =>
        CheckRecordBindingRow(RecordRowFields(fields, list::size(members)), subject, written, solution);
    #[k::equation(owise)]
    existing_structural_binding_checks: (_, _, _, solution) => solution;
}

#[k::function(partial)]
fn CheckRecordBindingRow(
    children: k::Term<List<CoveragePattern>>, subject: k::Term<TypeRef>,
    written: k::Term<string::String>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckRecordBindingRow;
    #[k::requires(RecordRowHasRecordNames([RowPattern::Pattern(ColumnHead::Record(written), children)], [subject]))]
    covered_record_binding: (children, subject, written, solution) =>
        FinishRecordCoverage(RecordRowUseful([Matrix::Row([RowPattern::Pattern(ColumnHead::Record(written), children)])],
            [RowPattern::Any()], [subject]), "refutable-let-pattern", solution);
    #[k::equation(owise)]
    existing_structural_field_checks: (_, _, _, solution) => solution;
}

#[k::function(partial, internal)]
pub fn CheckEnumRecordBindingCoverage(
    subject: k::Term<TypeRef>, arm: k::Term<ArmPlan>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckEnumRecordBindingCoverage;
    // Plain let checks the residual domain of one row.
    binding_must_cover_enum_domain: (subject @ Expected::DeclaredEnum(_, _, variants),
            PlannedArm::Variant(_, _, index, fields, _, PlannedArm::End(), _), solution) =>
        CheckSingleEnumBindingRow(subject, variants, index, fields, solution);
    binding_must_cover_prelude_domain: (subject @ Expected::PreludeEnum(_, _),
            PlannedArm::Variant(_, _, index, fields, _, PlannedArm::End(), _), solution) =>
        CheckSingleEnumBindingRow(subject, SourcePreludeVariants(subject), index, fields, solution);
    binding_must_cover_fixed_enum_domain: (subject @ Expected::Fixed(AggregateType::Enum(_, variants)),
            PlannedArm::Variant(_, _, index, fields, _, PlannedArm::End(), _), solution) =>
        CheckSingleEnumBindingRow(subject, StructuralEnumVariants(variants), index, fields, solution);
}

#[k::function(partial)]
fn CheckSingleEnumBindingRow(
    subject: k::Term<TypeRef>, variants: k::Term<List<SourceEnumVariant>>, index: k::Term<Int>,
    fields: k::Term<List<PlannedVariantBinding>>, solution: k::Term<Solution>,
) -> k::Term<Solution> {
    let row = [EnumRecordPattern(index, fields, variants)];
    CheckEnumBindingRowNames(RecordRowHasRecordNames(row, [subject]), row, subject, solution)
}

#[k::function(partial)]
fn CheckEnumBindingRowNames(
    available: k::Term<Bool>, row: k::Term<List<CoveragePattern>>, subject: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckEnumBindingRowNames;
    named_enum_binding_row: (true, row, subject, solution) =>
        FinishRecordCoverage(RecordRowUseful([Matrix::Row(row)], [RowPattern::Any()], [subject]),
            "refutable-let-pattern", solution);
    enum_binding_source_name_unavailable: (false, _, _, solution) =>
        WithError(solution, "unsupported-nested-record-match-provenance");
}

#[k::function(partial, internal)]
pub fn CheckSourceRowCoverage(
    arms: k::Term<ArmPlan>, rows: k::Term<List<CoverageRow>>, subject: k::Term<TypeRef>,
    missing: k::Term<string::String>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckSourceRowCoverage;
    nested_record_constructor_row: (PlannedArm::Record(_, _, written, RecordTests::Case(_, fields), _, rest),
            rows, subject @ Expected::NamedRecord(_, source_fields), missing, solution) =>
        CheckRecordRow([RowPattern::Pattern(ColumnHead::Record(written), RecordRowFields(fields, list::size(source_fields)))],
            rest, rows, subject, missing, solution);
    enum_record_tag_row: (PlannedArm::Variant(_, _, index, fields, _, rest, _),
            rows, subject @ Expected::DeclaredEnum(_, _, variants), missing, solution) =>
        CheckRecordRow([EnumRecordPattern(index, fields, variants)], rest, rows, subject, missing, solution);
    prelude_record_tag_row: (PlannedArm::Variant(_, _, index, fields, _, rest, _),
            rows, subject @ Expected::PreludeEnum(_, _), missing, solution) =>
        CheckRecordRow([EnumRecordPattern(index, fields, SourcePreludeVariants(subject))], rest, rows, subject, missing, solution);
    fixed_enum_record_tag_row: (PlannedArm::Variant(_, _, index, fields, _, rest, _),
            rows, subject @ Expected::Fixed(AggregateType::Enum(_, variants)), missing, solution) =>
        CheckRecordRow([EnumRecordPattern(index, fields, StructuralEnumVariants(variants))], rest, rows, subject, missing, solution);
    nested_record_default_row: (PlannedArm::CatchAll(_, rest), rows, subject, missing, solution) =>
        CheckRecordRow([RowPattern::Any()], rest, rows, subject, missing, solution);
    nested_record_last_row: (PlannedArm::End(), rows, subject, missing, solution) =>
        FinishRecordCoverage(RecordRowUseful(rows, [RowPattern::Any()], [subject]), missing, solution);
}

#[k::function(partial)]
fn CheckRecordRow(
    row: k::Term<List<CoveragePattern>>, rest: k::Term<ArmPlan>, rows: k::Term<List<CoverageRow>>,
    subject: k::Term<TypeRef>, missing: k::Term<string::String>, solution: k::Term<Solution>,
) -> k::Term<Solution> {
    CheckRecordRowNames(RecordRowHasRecordNames(row, [subject]), row, rest, rows, subject, missing, solution)
}

#[k::function(partial)]
fn CheckRecordRowNames(
    available: k::Term<Bool>, row: k::Term<List<CoveragePattern>>, rest: k::Term<ArmPlan>,
    rows: k::Term<List<CoverageRow>>, subject: k::Term<TypeRef>, missing: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckRecordRowNames;
    nested_record_check_usefulness: (true, row, rest, rows, subject, missing, solution) =>
        KeepUsefulRecordRow(RecordRowUseful(rows, row, [subject]), row, rest, rows, subject, missing, solution);
    nested_record_source_name_unavailable: (false, _, _, _, _, _, solution) =>
        WithError(solution, "unsupported-nested-record-match-provenance");
}

#[k::function(partial)]
fn FinishRecordCoverage(
    wildcard_useful: k::Term<Bool>, missing: k::Term<string::String>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for FinishRecordCoverage;
    nested_record_missing_case: (true, missing, solution) => WithError(solution, missing);
    nested_record_case_complete: (false, _, solution) => solution;
}

#[k::function(partial)]
fn KeepUsefulRecordRow(
    useful: k::Term<Bool>, row: k::Term<List<CoveragePattern>>, rest: k::Term<ArmPlan>, rows: k::Term<List<CoverageRow>>,
    subject: k::Term<TypeRef>, missing: k::Term<string::String>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for KeepUsefulRecordRow;
    nested_record_row_useful: (true, row, rest, rows, subject, missing, solution) =>
        CheckSourceRowCoverage(rest, list::concat(rows, list::item(Matrix::Row(row))), subject, missing, solution);
    nested_record_row_redundant: (false, _, _, _, _, _, solution) => WithError(solution, "unreachable-pattern");
}

// A tuple can expose closed source member types or a structural layout.
// Validate names before specializing a row whose source origin is unavailable.
#[k::function(partial)]
fn RecordRowHasRecordNames(row: k::Term<List<CoveragePattern>>, columns: k::Term<List<TypeRef>>) -> k::Term<Bool>;

k::equations! {
    for RecordRowHasRecordNames;
    covered_record_name_columns: ([], []) => true;
    record_constructor_column_names: ([RowPattern::Pattern(ColumnHead::Record(_), children), tail @ ..],
            [Expected::NamedRecord(_, fields), columns @ ..]) =>
        RecordRowHasRecordNames(children, RecordColumnTypes(fields)) && RecordRowHasRecordNames(tail, columns);
    #[k::requires(index >= 0 && index < list::size(variants))]
    enum_tag_column_names: ([RowPattern::Pattern(ColumnHead::EnumTag(index), children), tail @ ..],
            [Expected::DeclaredEnum(_, _, variants), columns @ ..]) =>
        RecordRowHasRecordNames(children, EnumTagColumnTypes(variants, index)) && RecordRowHasRecordNames(tail, columns);
    source_prelude_tag_column_names: ([RowPattern::Pattern(ColumnHead::EnumTag(index), children), tail @ ..],
            [reference @ Expected::PreludeEnum(_, _), columns @ ..]) =>
        PreludeRowHasColumnNames(index, children, tail, SourcePreludeVariants(reference), columns);
    structural_enum_tag_column_names: ([RowPattern::Pattern(ColumnHead::EnumTag(index), children), tail @ ..],
            [Expected::Fixed(AggregateType::Enum(_, variants)), columns @ ..]) =>
        PreludeRowHasColumnNames(index, children, tail, StructuralEnumVariants(variants), columns);
    tuple_constructor_column_names: ([RowPattern::Pattern(ColumnHead::Tuple(), children), tail @ ..],
            [Expected::Fixed(AggregateType::Tuple(members)), columns @ ..]) =>
        RecordRowHasRecordNames(children, TupleColumnTypes(Shape(members))) && RecordRowHasRecordNames(tail, columns);
    source_tuple_column_names: ([RowPattern::Pattern(ColumnHead::Tuple(), children), tail @ ..],
            [Expected::Product(members), columns @ ..]) =>
        RecordRowHasRecordNames(children, TupleColumnTypes(members)) && RecordRowHasRecordNames(tail, columns);
    record_wildcard_column_name: ([RowPattern::Any(), tail @ ..], [_, columns @ ..]) => RecordRowHasRecordNames(tail, columns);
    unit_column: ([RowPattern::Pattern(ColumnHead::Unit(), []), tail @ ..],
            [Expected::Fixed(AggregateType::Unit()), columns @ ..]) => RecordRowHasRecordNames(tail, columns);
    record_bool_column_name: ([RowPattern::Pattern(ColumnHead::Boolean(_), []), tail @ ..], [_, columns @ ..]) =>
        RecordRowHasRecordNames(tail, columns);
    record_integer_column_name: ([RowPattern::Pattern(ColumnHead::Integer(_), []), tail @ ..], [_, columns @ ..]) =>
        RecordRowHasRecordNames(tail, columns);
    #[k::equation(owise)]
    missing_record_column_name: (_, _) => false;
}

#[k::function(partial)]
fn PreludeRowHasColumnNames(
    index: k::Term<Int>, children: k::Term<List<CoveragePattern>>, tail: k::Term<List<CoveragePattern>>,
    variants: k::Term<List<SourceEnumVariant>>, columns: k::Term<List<TypeRef>>,
) -> k::Term<Bool>;

k::equations! {
    for PreludeRowHasColumnNames;
    #[k::requires(index >= 0 && index < list::size(variants))]
    known_prelude_tag_columns: (index, children, tail, variants, columns) =>
        RecordRowHasRecordNames(children, EnumTagColumnTypes(variants, index)) && RecordRowHasRecordNames(tail, columns);
    #[k::equation(owise)]
    unavailable_prelude_tag_columns: (_, _, _, _, _) => false;
}

#[k::function(partial)]
fn RecordRowFields(fields: k::Term<List<PlannedVariantBinding>>, arity: k::Term<Int>) -> k::Term<List<CoveragePattern>> {
    OrderRecordRowFields(IndexRecordRowFields(fields, map::empty()), 0, arity)
}

#[k::function(partial)]
fn IndexRecordRowFields(
    fields: k::Term<List<PlannedVariantBinding>>, patterns: k::Term<Map<Int, CoveragePattern>>,
) -> k::Term<Map<Int, CoveragePattern>>;

k::equations! {
    for IndexRecordRowFields;
    index_record_constructor: ([FieldSlot::RecordProduct(index, Expected::Fixed(AggregateType::Record(layout)), written, children), rest @ ..], patterns) =>
        IndexRecordRowFields(rest, map::update(patterns, index,
            RowPattern::Pattern(ColumnHead::Record(written), RecordRowFields(children, list::size(layout)))));
    index_enum_projected_record: ([FieldSlot::ProjectedRecord(index, _, Expected::Fixed(AggregateType::Record(layout)), written, children, _), rest @ ..], patterns) =>
        IndexRecordRowFields(rest, map::update(patterns, index,
            RowPattern::Pattern(ColumnHead::Record(written), RecordRowFields(children, list::size(layout)))));
    index_record_tuple: ([FieldSlot::Product(index, Expected::Fixed(AggregateType::Tuple(members)), children), rest @ ..], patterns) =>
        IndexRecordRowFields(rest, map::update(patterns, index,
            RowPattern::Pattern(ColumnHead::Tuple(), RecordRowFields(children, list::size(TupleColumnTypes(Shape(members)))))));
    index_nested_enum_tag: ([FieldSlot::Nested(index, Expected::Fixed(AggregateType::Enum(_, variants)), tag, _, children), rest @ ..], patterns) =>
        IndexRecordRowFields(rest, map::update(patterns, index,
            RowPattern::Pattern(ColumnHead::EnumTag(tag),
                RecordRowFields(children, NestedRowArity(list::get(variants, tag))))));
    index_closed_projected_tuple: ([FieldSlot::ProjectedTuple(index, _, Expected::Fixed(AggregateType::Tuple(members)), children, _), rest @ ..], patterns) =>
        IndexRecordRowFields(list::concat(list::item(FieldSlot::Product(index, Expected::Fixed(AggregateType::Tuple(members)), children)), rest), patterns);
    index_enum_projected_tuple: ([FieldSlot::ProjectedProduct(index, _, Expected::Fixed(AggregateType::Tuple(members)), steps), rest @ ..], patterns) =>
        IndexRecordRowFields(rest, map::update(patterns, index,
            ProjectedTupleRow(Shape(members), ExtractProductTests(steps, ProductTest::End()))));
    index_record_boolean: ([FieldSlot::Boolean(index, _, _, value), rest @ ..], patterns) =>
        IndexRecordRowFields(rest, map::update(patterns, index, RowPattern::Pattern(ColumnHead::Boolean(value), [])));
    index_record_integer: ([FieldSlot::Integer(index, _, _, Pending::Number(value, _)), rest @ ..], patterns) =>
        IndexRecordRowFields(rest, map::update(patterns, index, RowPattern::Pattern(ColumnHead::Integer(value), [])));
    index_record_binding: ([FieldSlot::Field(_, _, _), rest @ ..], patterns) => IndexRecordRowFields(rest, patterns);
    index_record_unit: ([FieldSlot::UnitConstraint(index, _), rest @ ..], patterns) =>
        IndexRecordRowFields(rest, map::update(patterns, index, RowPattern::Pattern(ColumnHead::Unit(), [])));
    indexed_record_fields: ([], patterns) => patterns;
}

// BindProduct has already checked these tuple shape and scalar constraints.
// Use its established projection paths and preserve all tests in one child row.
#[k::function(partial)]
fn CanIndexTupleTests(tests: k::Term<ProductTests>) -> k::Term<Bool>;

k::equations! {
    for CanIndexTupleTests;
    projected_boolean_column: (ProductTest::Boolean(_, _, _, rest)) => CanIndexTupleTests(rest);
    projected_integer_column: (ProductTest::Integer(_, _, Pending::Number(_, _), rest)) => CanIndexTupleTests(rest);
    no_projected_tuple_tests: (ProductTest::End()) => true;
    #[k::equation(owise)]
    unsupported_projected_tuple_test: (_) => false;
}

#[k::function(partial)]
fn ProjectedTupleRow(members: k::Term<TypeRefs>, tests: k::Term<ProductTests>) -> k::Term<CoveragePattern> {
    let paths = IndexTupleTests(ProductDiscriminants(tests, Path::Subject()), map::empty());
    RowPattern::Pattern(ColumnHead::Tuple(), ProjectedTupleFields(members, Path::Subject(), 0, paths))
}

#[k::function(partial)]
fn IndexTupleTests(
    tests: k::Term<List<Discriminant>>, paths: k::Term<Map<PatternPath, CoveragePattern>>,
) -> k::Term<Map<PatternPath, CoveragePattern>>;

k::equations! {
    for IndexTupleTests;
    index_tuple_boolean: ([Test::Tag(path, value, 2), rest @ ..], paths) =>
        IndexTupleTests(rest, map::update(paths, path, RowPattern::Pattern(ColumnHead::Boolean(value == 1), [])));
    index_tuple_integer: ([Test::Integer(path, value), rest @ ..], paths) =>
        IndexTupleTests(rest, map::update(paths, path, RowPattern::Pattern(ColumnHead::Integer(value), [])));
    no_more_tuple_tests: ([], paths) => paths;
}

#[k::function(partial)]
fn ProjectedTupleFields(
    members: k::Term<TypeRefs>, tuple: k::Term<PatternPath>, index: k::Term<Int>,
    paths: k::Term<Map<PatternPath, CoveragePattern>>,
) -> k::Term<List<CoveragePattern>>;

#[k::function(partial)]
fn ProjectedTupleField(
    ty: k::Term<TypeRef>, path: k::Term<PatternPath>, paths: k::Term<Map<PatternPath, CoveragePattern>>,
) -> k::Term<CoveragePattern>;

k::equations! {
    for ProjectedTupleFields;
    next_projected_tuple_member: (RefMembers::More(ty, rest), tuple, index, paths) =>
        list::concat(list::item(ProjectedTupleField(ty, Path::TupleField(tuple, index), paths)),
            ProjectedTupleFields(rest, tuple, index + 1, paths));
    no_more_projected_tuple_members: (RefMembers::End(), _, _, _) => [];
}

k::equations! {
    for ProjectedTupleField;
    nested_projected_tuple_member: (Expected::Fixed(AggregateType::Tuple(members)), path, paths) =>
        RowPattern::Pattern(ColumnHead::Tuple(), ProjectedTupleFields(Shape(members), path, 0, paths));
    #[k::equation(owise)]
    projected_tuple_scalar_member: (_, path, paths) => ScalarRowAtPath(path, paths);
}

#[k::function(partial)]
fn ScalarRowAtPath(
    path: k::Term<PatternPath>, paths: k::Term<Map<PatternPath, CoveragePattern>>,
) -> k::Term<CoveragePattern> {
    if map::in_keys(path, paths) { map::get(paths, path) } else { RowPattern::Any() }
}

#[k::function(partial)]
fn OrderRecordRowFields(
    patterns: k::Term<Map<Int, CoveragePattern>>, index: k::Term<Int>, arity: k::Term<Int>,
) -> k::Term<List<CoveragePattern>>;

k::equations! {
    for OrderRecordRowFields;
    #[k::requires(index < arity && map::in_keys(index, patterns))]
    order_present_record_field: (patterns, index, arity) =>
        list::concat(list::item(map::get(patterns, index)), OrderRecordRowFields(patterns, index + 1, arity));
    #[k::requires(index < arity && !map::in_keys(index, patterns))]
    order_wildcard_record_field: (patterns, index, arity) =>
        list::concat([RowPattern::Any()], OrderRecordRowFields(patterns, index + 1, arity));
    #[k::requires(index == arity)]
    order_record_fields_complete: (_, index, arity) => [];
}

#[k::function(partial)]
fn RecordColumnTypes(fields: k::Term<List<SourceRecordField>>) -> k::Term<List<TypeRef>>;

k::equations! {
    for RecordColumnTypes;
    no_record_columns: ([]) => [];
    next_record_column: ([field, rest @ ..]) =>
        list::concat(list::item(SourceRecordFieldType(field)), RecordColumnTypes(rest));
}

#[k::function(partial)]
fn TupleColumnTypes(members: k::Term<TypeRefs>) -> k::Term<List<TypeRef>>;

k::equations! {
    for TupleColumnTypes;
    no_record_tuple_columns: (RefMembers::End()) => [];
    next_record_tuple_column: (RefMembers::More(ty, rest)) =>
        list::concat(list::item(ty), TupleColumnTypes(rest));
}

// A source prelude supplies child references alongside its resolved payload layout.
#[k::function(partial)]
fn SourcePreludeVariants(reference: k::Term<TypeRef>) -> k::Term<List<SourceEnumVariant>> {
    ClosedPreludeVariantsOf(reference, Resolved(reference, Types::Substitution(map::empty(), set::empty())))
}

#[k::function(partial)]
fn ClosedPreludeVariantsOf(shape: k::Term<TypeRef>, layout: k::Term<ValueType>) -> k::Term<List<SourceEnumVariant>>;

k::equations! {
    for ClosedPreludeVariantsOf;
    option_tag_columns: (Expected::PreludeEnum(Prelude::Option(), RefMembers::More(payload, RefMembers::End())),
            AggregateType::Enum(_, [Variant::Case("None", Payload::Unit()), Variant::Case("Some", Payload::Tuple(members))])) =>
        [SourceVariant::Case("None", SourcePayload::Unit()),
            SourceVariant::Case("Some", SourcePayload::Tuple(RefMembers::More(payload, RefMembers::End()), members))];
    result_tag_columns: (Expected::PreludeEnum(Prelude::Result(),
            RefMembers::More(ok, RefMembers::More(err, RefMembers::End()))),
            AggregateType::Enum(_, [Variant::Case("Ok", Payload::Tuple(ok_members)), Variant::Case("Err", Payload::Tuple(err_members))])) =>
        [SourceVariant::Case("Ok", SourcePayload::Tuple(RefMembers::More(ok, RefMembers::End()), ok_members)),
            SourceVariant::Case("Err", SourcePayload::Tuple(RefMembers::More(err, RefMembers::End()), err_members))];
    #[k::equation(owise)]
    unavailable_closed_prelude: (_, _) => [];
}

#[k::function(partial)]
fn StructuralEnumVariants(variants: k::Term<List<EnumVariant>>) -> k::Term<List<SourceEnumVariant>>;

k::equations! {
    for StructuralEnumVariants;
    structural_unit_variant: ([Variant::Case(name, Payload::Unit()), rest @ ..]) =>
        list::concat(list::item(SourceVariant::Case(name, SourcePayload::Unit())), StructuralEnumVariants(rest));
    structural_tuple_variant: ([Variant::Case(name, Payload::Tuple(members)), rest @ ..]) =>
        list::concat(list::item(SourceVariant::Case(name, SourcePayload::Tuple(Shape(members), members))), StructuralEnumVariants(rest));
    structural_record_variant: ([Variant::Case(name, Payload::Record(fields)), rest @ ..]) =>
        list::concat(list::item(SourceVariant::Case(name, SourcePayload::Record(fields))), StructuralEnumVariants(rest));
    no_more_structural_variants: ([]) => [];
}

#[k::function(partial)]
fn EnumTagColumnTypes(variants: k::Term<List<SourceEnumVariant>>, index: k::Term<Int>) -> k::Term<List<TypeRef>> {
    EnumPayloadColumnTypes(list::get(variants, index))
}

#[k::function(partial)]
fn EnumPayloadColumnTypes(variant: k::Term<SourceEnumVariant>) -> k::Term<List<TypeRef>>;

k::equations! {
    for EnumPayloadColumnTypes;
    enum_unit_columns: (SourceVariant::Case(_, SourcePayload::Unit())) => [];
    enum_positional_columns: (SourceVariant::Case(_, SourcePayload::Tuple(members, _))) => TupleColumnTypes(members);
    enum_named_columns: (SourceVariant::Case(_, SourcePayload::Record(fields))) => RecordColumnTypes(fields);
}

#[k::function(partial)]
fn RecordWildcards(arity: k::Term<Int>) -> k::Term<List<CoveragePattern>>;

k::equations! {
    for RecordWildcards;
    no_record_wildcards: (0) => [];
    #[k::requires(arity > 0)]
    one_more_record_wildcard: (arity) => list::concat([RowPattern::Any()], RecordWildcards(arity - 1));
}

#[k::function(partial)]
fn RecordColumnHeads(rows: k::Term<List<CoverageRow>>) -> k::Term<Set<CoverageHead>>;

k::equations! {
    for RecordColumnHeads;
    next_record_column_head: ([Matrix::Row([RowPattern::Pattern(head, _), ..]), rest @ ..]) =>
        set::union(set::item(head), RecordColumnHeads(rest));
    no_head_from_record_default: ([Matrix::Row([RowPattern::Any(), ..]), rest @ ..]) => RecordColumnHeads(rest);
    no_record_column_heads: ([]) => set::empty();
}

#[k::function(partial)]
fn SpecializeRecordRows(
    rows: k::Term<List<CoverageRow>>, head: k::Term<CoverageHead>, arity: k::Term<Int>,
) -> k::Term<List<CoverageRow>>;

k::equations! {
    for SpecializeRecordRows;
    specialize_next_record_row: ([Matrix::Row(patterns), rest @ ..], head, arity) =>
        SpecializeRecordRow(patterns, rest, head, arity);
    no_specialized_record_rows: ([], _, _) => [];
}

#[k::function(partial)]
fn SpecializeRecordRow(
    patterns: k::Term<List<CoveragePattern>>, rest: k::Term<List<CoverageRow>>,
    head: k::Term<CoverageHead>, arity: k::Term<Int>,
) -> k::Term<List<CoverageRow>>;

k::equations! {
    for SpecializeRecordRow;
    wildcard_matches_record_head: ([RowPattern::Any(), tail @ ..], rest, head, arity) =>
        list::concat(list::item(Matrix::Row(list::concat(RecordWildcards(arity), tail))),
            SpecializeRecordRows(rest, head, arity));
    explicit_record_head: ([RowPattern::Pattern(written, fields), tail @ ..], rest, head, arity) =>
        IncludeSpecializedRecordRow(kequal::eq(written, head), fields, tail, SpecializeRecordRows(rest, head, arity));
}

#[k::function(partial)]
fn IncludeSpecializedRecordRow(
    include: k::Term<Bool>, fields: k::Term<List<CoveragePattern>>,
    tail: k::Term<List<CoveragePattern>>, rest: k::Term<List<CoverageRow>>,
) -> k::Term<List<CoverageRow>>;

k::equations! {
    for IncludeSpecializedRecordRow;
    row_matches_record_head: (true, fields, tail, rest) =>
        list::concat(list::item(Matrix::Row(list::concat(fields, tail))), rest);
    row_excluded_by_record_head: (false, _, _, rest) => rest;
}

#[k::function(partial)]
fn DefaultRecordRows(rows: k::Term<List<CoverageRow>>) -> k::Term<List<CoverageRow>>;

k::equations! {
    for DefaultRecordRows;
    keep_record_wildcard_row: ([Matrix::Row([RowPattern::Any(), tail @ ..]), rest @ ..]) =>
        list::concat(list::item(Matrix::Row(tail)), DefaultRecordRows(rest));
    skip_explicit_record_row: ([Matrix::Row([RowPattern::Pattern(_, _), ..]), rest @ ..]) => DefaultRecordRows(rest);
    no_default_record_rows: ([]) => [];
}

#[k::function(partial)]
fn RecordRowUseful(
    rows: k::Term<List<CoverageRow>>, query: k::Term<List<CoveragePattern>>, columns: k::Term<List<TypeRef>>,
) -> k::Term<Bool>;

k::equations! {
    for RecordRowUseful;
    record_query_columns_finished: (rows, [], []) => list::size(rows) == 0;

    #[k::requires(string::eq(written, declared))]
    query_declared_record_head: (rows, [RowPattern::Pattern(ColumnHead::Record(written), children), tail @ ..],
            [Expected::NamedRecord(declared, fields), columns @ ..]) =>
        UseRecordParts(rows, ColumnHead::Record(declared), children, tail, RecordColumnTypes(fields), columns);

    // A name outside the declared constructor set is useful immediately.
    #[k::requires(string::ne(written, declared))]
    query_foreign_record_head: (_, [RowPattern::Pattern(ColumnHead::Record(written), _), ..],
            [Expected::NamedRecord(declared, _), ..]) => true;

    query_enum_tag_head: (rows, [RowPattern::Pattern(head @ ColumnHead::EnumTag(index), children), tail @ ..],
            [Expected::DeclaredEnum(_, _, variants), columns @ ..]) =>
        UseRecordParts(rows, head, children, tail, EnumTagColumnTypes(variants, index), columns);

    // A concrete tag query reaches here only after bounds/provenance validation.
    query_source_prelude_tag_head: (rows, [RowPattern::Pattern(head @ ColumnHead::EnumTag(index), children), tail @ ..],
            [reference @ Expected::PreludeEnum(_, _), columns @ ..]) =>
        UseRecordParts(rows, head, children, tail, EnumTagColumnTypes(SourcePreludeVariants(reference), index), columns);
    query_structural_enum_tag_head: (rows, [RowPattern::Pattern(head @ ColumnHead::EnumTag(index), children), tail @ ..],
            [Expected::Fixed(AggregateType::Enum(_, variants)), columns @ ..]) =>
        UseRecordParts(rows, head, children, tail, EnumTagColumnTypes(StructuralEnumVariants(variants), index), columns);

    query_anonymous_tuple_head: (rows, [RowPattern::Pattern(ColumnHead::Tuple(), children), tail @ ..],
            [Expected::Fixed(AggregateType::Tuple(members)), columns @ ..]) =>
        UseRecordParts(rows, ColumnHead::Tuple(), children, tail, TupleColumnTypes(Shape(members)), columns);
    query_source_tuple_head: (rows, [RowPattern::Pattern(ColumnHead::Tuple(), children), tail @ ..],
            [Expected::Product(members), columns @ ..]) =>
        UseRecordParts(rows, ColumnHead::Tuple(), children, tail, TupleColumnTypes(members), columns);

    query_unit_head: (rows, [RowPattern::Pattern(head @ ColumnHead::Unit(), []), tail @ ..],
            [Expected::Fixed(AggregateType::Unit()), columns @ ..]) =>
        RecordRowUseful(SpecializeRecordRows(rows, head, 0), tail, columns);
    query_record_boolean: (rows, [RowPattern::Pattern(head @ ColumnHead::Boolean(_), []), tail @ ..], [_, columns @ ..]) =>
        RecordRowUseful(SpecializeRecordRows(rows, head, 0), tail, columns);
    query_record_integer: (rows, [RowPattern::Pattern(head @ ColumnHead::Integer(_), []), tail @ ..], [_, columns @ ..]) =>
        RecordRowUseful(SpecializeRecordRows(rows, head, 0), tail, columns);

    // Completeness follows the pinned checker's count of distinct written names
    // in this matrix column. The specialization itself uses the declared name.
    query_record_wildcard: (rows, [RowPattern::Any(), tail @ ..], [ty, columns @ ..]) =>
        UseRecordWildcard(RecordColumnHeads(rows), rows, tail, ty, columns);
}

#[k::function(partial)]
fn UseRecordParts(
    rows: k::Term<List<CoverageRow>>, head: k::Term<CoverageHead>, children: k::Term<List<CoveragePattern>>,
    query_tail: k::Term<List<CoveragePattern>>, fields: k::Term<List<TypeRef>>, columns: k::Term<List<TypeRef>>,
) -> k::Term<Bool> {
    RecordRowUseful(SpecializeRecordRows(rows, head, list::size(fields)),
        list::concat(children, query_tail), list::concat(fields, columns))
}

#[k::function(partial)]
fn UseRecordWildcard(
    heads: k::Term<Set<CoverageHead>>, rows: k::Term<List<CoverageRow>>, tail: k::Term<List<CoveragePattern>>,
    ty: k::Term<TypeRef>, columns: k::Term<List<TypeRef>>,
) -> k::Term<Bool>;

k::equations! {
    for UseRecordWildcard;
    #[k::requires(set::size(heads) == 1)]
    complete_written_record_signature: (heads, rows, tail, Expected::NamedRecord(declared, fields), columns) =>
        UseRecordParts(rows, ColumnHead::Record(declared), RecordWildcards(list::size(fields)), tail, RecordColumnTypes(fields), columns);
    #[k::requires(set::contains(ColumnHead::Tuple(), heads))]
    complete_record_tuple_signature: (heads, rows, tail, Expected::Fixed(AggregateType::Tuple(members)), columns) =>
        UseRecordTupleWildcard(rows, tail, TupleColumnTypes(Shape(members)), columns);
    #[k::requires(set::contains(ColumnHead::Tuple(), heads))]
    complete_source_tuple_signature: (heads, rows, tail, Expected::Product(members), columns) =>
        UseRecordTupleWildcard(rows, tail, TupleColumnTypes(members), columns);
    #[k::requires(set::contains(ColumnHead::Unit(), heads))]
    complete_unit_signature: (heads, rows, tail, Expected::Fixed(AggregateType::Unit()), columns) =>
        RecordRowUseful(SpecializeRecordRows(rows, ColumnHead::Unit(), 0), tail, columns);
    #[k::requires(set::size(heads) == 2)]
    both_record_boolean_values: (heads, rows, tail, Expected::Fixed(Type::Bool()), columns) =>
        CheckFalseRecordColumn(RecordRowUseful(SpecializeRecordRows(rows, ColumnHead::Boolean(true), 0), tail, columns),
            rows, tail, columns);
    #[k::requires(set::size(heads) == list::size(variants) && list::size(variants) > 0)]
    complete_enum_tag_signature: (heads, rows, tail, Expected::DeclaredEnum(_, _, variants), columns) =>
        UseEnumTagWildcards(rows, tail, variants, 0, columns);
    #[k::requires(set::size(heads) == 2 && list::size(SourcePreludeVariants(reference)) == 2)]
    complete_source_prelude_signature: (heads, rows, tail, reference @ Expected::PreludeEnum(_, _), columns) =>
        UseEnumTagWildcards(rows, tail, SourcePreludeVariants(reference), 0, columns);
    #[k::requires(set::size(heads) == list::size(variants) && list::size(variants) > 0)]
    complete_structural_enum_signature: (heads, rows, tail, Expected::Fixed(AggregateType::Enum(_, variants)), columns) =>
        UseEnumTagWildcards(rows, tail, StructuralEnumVariants(variants), 0, columns);
    #[k::equation(owise)]
    open_record_column: (_, rows, tail, _, columns) => RecordRowUseful(DefaultRecordRows(rows), tail, columns);
}

#[k::function(partial)]
fn UseEnumTagWildcards(
    rows: k::Term<List<CoverageRow>>, tail: k::Term<List<CoveragePattern>>,
    variants: k::Term<List<SourceEnumVariant>>, index: k::Term<Int>, columns: k::Term<List<TypeRef>>,
) -> k::Term<Bool>;

#[k::function(partial)]
fn UseEnumTagWildcard(
    rows: k::Term<List<CoverageRow>>, tail: k::Term<List<CoveragePattern>>,
    index: k::Term<Int>, fields: k::Term<List<TypeRef>>, columns: k::Term<List<TypeRef>>,
) -> k::Term<Bool> {
    UseRecordParts(rows, ColumnHead::EnumTag(index), RecordWildcards(list::size(fields)), tail, fields, columns)
}

k::equations! {
    for UseEnumTagWildcards;
    any_enum_tag_wildcard_useful: (rows, tail, [variant, rest @ ..], index, columns) =>
        UseRemainingEnumTags(UseEnumTagWildcard(rows, tail, index, EnumPayloadColumnTypes(variant), columns),
            rows, tail, rest, index + 1, columns);
    no_enum_tag_wildcards_useful: (_, _, [], _, _) => false;
}

#[k::function(partial)]
fn UseRemainingEnumTags(
    useful: k::Term<Bool>, rows: k::Term<List<CoverageRow>>, tail: k::Term<List<CoveragePattern>>,
    variants: k::Term<List<SourceEnumVariant>>, index: k::Term<Int>, columns: k::Term<List<TypeRef>>,
) -> k::Term<Bool> {
    if useful { true } else { UseEnumTagWildcards(rows, tail, variants, index, columns) }
}

#[k::function(partial)]
fn CheckFalseRecordColumn(
    true_is_useful: k::Term<Bool>, rows: k::Term<List<CoverageRow>>,
    tail: k::Term<List<CoveragePattern>>, columns: k::Term<List<TypeRef>>,
) -> k::Term<Bool>;

k::equations! {
    for CheckFalseRecordColumn;
    record_true_column_useful: (true, _, _, _) => true;
    check_record_false_column: (false, rows, tail, columns) =>
        RecordRowUseful(SpecializeRecordRows(rows, ColumnHead::Boolean(false), 0), tail, columns);
}

#[k::function(partial)]
fn UseRecordTupleWildcard(
    rows: k::Term<List<CoverageRow>>, tail: k::Term<List<CoveragePattern>>,
    fields: k::Term<List<TypeRef>>, columns: k::Term<List<TypeRef>>,
) -> k::Term<Bool> {
    UseRecordParts(rows, ColumnHead::Tuple(), RecordWildcards(list::size(fields)), tail, fields, columns)
}
