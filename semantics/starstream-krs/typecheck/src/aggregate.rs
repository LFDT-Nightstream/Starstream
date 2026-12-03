//! Register aggregate declarations and resolve their structural types in declaration order.

use crate::abi::{AbiCheck, CheckAbiSignatures, CheckedAbiSignatures, RegisterAbi};
use crate::annotations::{AnnotationResolution, ResolveGenericArguments, ResolvedAnnotation, ScopedAnnotation, ScopedTupleType, TypeNameOccupied};
use crate::calls::{BindTypeNames, CallableRegistration, Callables, PreludeTypeBindings, RegisterModuleCallables, SignatureError, SignatureIssue, UniqueFunctionNames};
use crate::names::IdentifierText;
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Qualified};
use crate::types::Expected;
use k::builtin::{Bool, List, Map, Set, kequal, list, map, set, string};
use starstream_syntax::abi::AbiDeclaration;
use starstream_syntax::aggregate::{
    Aggregate, FieldList, FieldSyntax, Fields, VariantList, VariantSyntax, Variants,
};
use starstream_syntax::{
    SourceDeclarations, SourceIdentifier, SourceProgram,
};
use starstream_typed_ast::aggregate::{
    EnumVariant, Field, Payload, RecordField, Variant, VariantPayload,
};
use starstream_syntax::{utxo::Utxo, token::Token};
use starstream_typed_ast::call::{DeclId, DeclKind};
use starstream_typed_ast::value_type::{AggregateType, Representation, Members as TypeMembers, ValueType, ValueTypes};

k::sorts! { AggregateRegistry; AggregateMembers; }

#[k::constructors(sort = AggregateRegistry, result = k::KResult, internal)]
pub enum Registry {
    #[k::syntax("#registeredTypes({types}, {scope}, {names}, {issues})")]
    Known { types: Map<string::String, ValueType>, scope: Map<BindingName, Binding>, names: List<string::String>, issues: List<SignatureIssue> },
    #[k::syntax("#stopAggregateRegistration({reason})")]
    Stopped { reason: string::String },
    #[k::syntax("#deferAggregateRegistration({reason})")]
    Deferred { reason: string::String },
}

#[k::constructors(sort = AggregateMembers, result = k::KResult, internal)]
pub enum Members {
    #[k::syntax("#aggregateFields({names}, {fields})")]
    Fields { names: Set<string::String>, fields: List<RecordField> },
    #[k::syntax("#aggregateVariants({names}, {variants})")]
    Variants { names: Set<string::String>, variants: List<EnumVariant> },
    #[k::syntax("#invalidAggregateMembers({reason})")]
    Invalid { reason: string::String },
    #[k::syntax("#unresolvedAggregateMembers")]
    Unresolved(),
}

#[k::function(total)]
fn BuiltinTypes() -> k::Term<Map<string::String, ValueType>> {
    map::update(map::update(map::empty(), "Utxo", AggregateType::AnyUtxo()), "Token", AggregateType::AnyToken())
}

#[k::function(partial, internal)]
pub fn ImportTypeScope() -> k::Term<Map<BindingName, Binding>> {
    BindTypeNames(map::keys_list(BuiltinTypes()), 0, BuiltinTypes(), PreludeTypeBindings())
}

#[k::function(partial, internal)]
pub fn RegisteredAggregates(
    source: k::Term<SourceProgram>, module: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry> {
    if UniqueFunctionNames(source) {
        RegisterAggregates(source, module, Registry::Known(map::empty(), scope, [], []))
    } else {
        Registry::Stopped("function-already-defined")
    }
}

#[k::function(total, internal)]
pub fn RegisteredTypeScope(registry: k::Term<AggregateRegistry>) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for RegisteredTypeScope;
    declaration_scope: (Registry::Known(_, scope, _, _)) => scope;
    #[k::equation(owise)]
    incomplete_scope: (_) => map::empty();
}

#[k::function(total, internal)]
pub fn DeclarationIssues(registry: k::Term<AggregateRegistry>) -> k::Term<List<SignatureIssue>>;

k::equations! {
    for DeclarationIssues;
    collected_type_issues: (Registry::Known(_, _, _, issues)) => issues;
    #[k::equation(owise)]
    unavailable_type_issues: (_) => [];
}

#[k::function(total, internal)]
pub fn RegisteredCallableNames(registry: k::Term<AggregateRegistry>) -> k::Term<List<string::String>>;

k::equations! {
    for RegisteredCallableNames;
    collected_callable_names: (Registry::Known(_, _, names, _)) => names;
    #[k::equation(owise)]
    unavailable_callable_names: (_) => [];
}

#[k::function(total, internal)]
pub fn RegistrationFailureOutcome(registry: k::Term<AggregateRegistry>) -> k::Term<string::String>;

k::equations! {
    for RegistrationFailureOutcome;
    unsupported_registration: (Registry::Deferred(_)) => "unsupported";
    #[k::equation(owise)]
    other_registration_status: (_) => "rejected";
}

#[k::function(total, internal)]
pub fn AggregateTypes(registry: k::Term<AggregateRegistry>) -> k::Term<Map<string::String, ValueType>>;

#[k::function(total, internal)]
pub fn ReservedType(name: k::Term<string::String>) -> k::Term<Bool> {
    set::contains(name, set::from_list([
        "bool", "i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64", "Option", "Result",
    ]))
}

k::equations! {
    for AggregateTypes;
    known: (Registry::Known(types, _, _, _)) => types;
    #[k::equation(owise)]
    incomplete: (_) => map::empty();
}

#[k::function(total, internal)]
pub fn AggregateRegistrationError(registry: k::Term<AggregateRegistry>) -> k::Term<string::String>;

k::equations! {
    for AggregateRegistrationError;
    known_types: (Registry::Known(_, _, _, _)) => "";
    failed_registration: (Registry::Stopped(reason)) => reason;
    deferred_registration: (Registry::Deferred(reason)) => reason;
}

#[k::function(partial, internal)]
pub fn RegisterAggregates(
    source: k::Term<SourceProgram>, module: k::Term<string::String>,
    registry: k::Term<AggregateRegistry>,
) -> k::Term<AggregateRegistry>;

#[k::function(partial, internal)]
pub fn RegisterAggregate(
    name: k::Term<SourceIdentifier>, members: k::Term<AggregateMembers>,
    types: k::Term<Map<string::String, ValueType>>, scope: k::Term<Map<BindingName, Binding>>, names: k::Term<List<string::String>>, issues: k::Term<List<SignatureIssue>>,
) -> k::Term<AggregateRegistry>;

#[k::function(total)]
fn RegisterAbiResult(
    name: k::Term<string::String>, module: k::Term<string::String>, checked: k::Term<CheckedAbiSignatures>,
    types: k::Term<Map<string::String, ValueType>>, scope: k::Term<Map<BindingName, Binding>>, names: k::Term<List<string::String>>, issues: k::Term<List<SignatureIssue>>,
) -> k::Term<AggregateRegistry>;

k::equations! {
    for RegisterAggregates;
    aggregate_declarations: (SourceDeclarations::More(head, rest), module, Registry::Known(types, scope, names, issues)) =>
        RegisterAggregates(rest, module, RegisterAggregates(head, module, Registry::Known(types, scope, names, issues)));
    #[k::requires(string::eq(IdentifierText(name), "Token"))]
    reserved_abi: (AbiDeclaration::Declare(name, _), _, Registry::Known(types, scope, names, issues)) =>
        RecordTypeFailure(IdentifierText(name), "reserved-abi-name", types, scope, names, issues);
    #[k::requires(string::ne(IdentifierText(name), "Token"))]
    register_abi: (AbiDeclaration::Declare(name, signatures), module, Registry::Known(types, scope, names, issues)) =>
        RegisterAbiResult(IdentifierText(name), module, CheckAbiSignatures(signatures, scope), types, scope, names, issues);
    #[k::requires(string::eq(IdentifierText(name), "Token"))]
    reserved_empty_abi: (AbiDeclaration::EmptyAbi(name), _, Registry::Known(types, scope, names, issues)) =>
        RecordTypeFailure(IdentifierText(name), "reserved-abi-name", types, scope, names, issues);
    #[k::requires(string::ne(IdentifierText(name), "Token"))]
    register_empty_abi: (AbiDeclaration::EmptyAbi(name), module, Registry::Known(types, scope, names, issues)) =>
        RegisterAbiResult(IdentifierText(name), module, AbiCheck::Ready([]), types, scope, names, issues);
    register_utxo_type: (Utxo::Declaration(name, _), module, Registry::Known(types, scope, names, issues)) =>
        RegisterResourceShape(IdentifierText(name), AggregateType::Resource(DeclId::Declared(module, DeclKind::Utxo(), IdentifierText(name))), types, scope, names, issues);
    register_empty_utxo_type: (Utxo::EmptyUtxo(name), module, Registry::Known(types, scope, names, issues)) =>
        RegisterResourceShape(IdentifierText(name), AggregateType::Resource(DeclId::Declared(module, DeclKind::Utxo(), IdentifierText(name))), types, scope, names, issues);
    register_token_type: (Token::Token(_, name, _), module, Registry::Known(types, scope, names, issues)) =>
        RegisterResourceShape(IdentifierText(name), AggregateType::ConcreteToken(DeclId::Declared(module, DeclKind::Token(), IdentifierText(name))), types, scope, names, issues);
    register_struct: (Aggregate::Struct(name, fields), _, Registry::Known(types, scope, names, issues)) =>
        RegisterAggregate(name, CheckAggregateFields(fields, scope, Members::Fields(set::empty(), [])), types, scope, names, issues);
    register_enum: (Aggregate::Enum(name, variants), _, Registry::Known(types, scope, names, issues)) =>
        RegisterAggregate(name, CheckAggregateVariants(variants, scope, Members::Variants(set::empty(), [])), types, scope, names, issues);
    register_empty_struct: (Aggregate::EmptyStruct(name), _, Registry::Known(types, scope, names, issues)) =>
        RegisterAggregate(name, Members::Fields(set::empty(), []), types, scope, names, issues);
    register_empty_enum: (Aggregate::EmptyEnum(name), _, Registry::Known(types, scope, names, issues)) =>
        RegisterAggregate(name, Members::Variants(set::empty(), []), types, scope, names, issues);
    #[k::equation(owise)]
    remaining_declaration: (source, module, registry) => RegisterRemainingDeclaration(source, module, registry);
}

k::equations! {
    for RegisterAbiResult;
    rejected_abi_members: (name, _, AbiCheck::Rejected(reason), types, scope, names, issues) => RecordTypeFailure(name, reason, types, scope, names, issues);
    unsupported_abi_members: (_, _, AbiCheck::Unsupported(), _, _, _, _) => Registry::Deferred("abi-signature");
    checked_abi_name: (name, module, AbiCheck::Ready(methods), types, scope, names, issues) =>
        PublishAbiType(ReservedType(name) || TypeNameOccupied(name, scope), name, module, methods, types, scope, names, issues);
}

#[k::function(total)]
fn PublishAbiType(
    occupied: k::Term<Bool>, name: k::Term<string::String>, module: k::Term<string::String>,
    methods: k::Term<List<starstream_typed_ast::abi::TypedAbiMethod>>,
    types: k::Term<Map<string::String, ValueType>>, scope: k::Term<Map<BindingName, Binding>>, names: k::Term<List<string::String>>, issues: k::Term<List<SignatureIssue>>,
) -> k::Term<AggregateRegistry>;

k::equations! {
    for PublishAbiType;
    occupied_abi_name: (true, name, _, _, types, scope, names, issues) => RecordTypeFailure(name, "type-already-defined", types, scope, names, issues);
    available_abi_name: (false, name, module, methods, types, scope, names, issues) =>
        Registry::Known(types, RegisterAbi(methods, DeclId::Declared(module, DeclKind::Abi(), name), name, scope), names, issues);
}

k::equations! {
    for RegisterAggregate;
    invalid_members: (name, Members::Invalid(reason), types, scope, names, issues) => RecordTypeFailure(IdentifierText(name), reason, types, scope, names, issues);
    unresolved_members: (_, Members::Unresolved(), _, _, _, _) => Registry::Deferred("aggregate-type-annotation");
    record: (name, Members::Fields(_, fields), types, scope, names, issues) =>
        RegisterShape(IdentifierText(name), AggregateType::Record(fields), types, scope, names, issues);
    variants: (name, Members::Variants(_, variants), types, scope, names, issues) =>
        RegisterEnumShape(IdentifierText(name), variants, types, scope, names, issues);
}

#[k::function(total)]
fn RegisterEnumShape(
    name: k::Term<string::String>, variants: k::Term<List<EnumVariant>>,
    types: k::Term<Map<string::String, ValueType>>, scope: k::Term<Map<BindingName, Binding>>, names: k::Term<List<string::String>>, issues: k::Term<List<SignatureIssue>>,
) -> k::Term<AggregateRegistry> {
    if !ReservedType(name) && !TypeNameOccupied(name, scope) && map::in_keys(Qualified::Namespace(name), scope) {
        RecordTypeFailure(name, "duplicate-module-namespace", types, scope, names, issues)
    } else {
        RegisterShape(name, AggregateType::Enum(Representation::Variant(), variants), types, scope, names, issues)
    }
}

#[k::function(total, internal)]
pub fn RegisterShape(
    name: k::Term<string::String>, shape: k::Term<ValueType>, types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>, names: k::Term<List<string::String>>, issues: k::Term<List<SignatureIssue>>,
) -> k::Term<AggregateRegistry> {
    if ReservedType(name) || TypeNameOccupied(name, scope) {
        RecordTypeFailure(name, "type-already-defined", types, scope, names, issues)
    } else {
        AddTypeShape(name, shape, types, scope, names, issues)
    }
}

#[k::function(total)]
fn RegisterResourceShape(
    name: k::Term<string::String>, shape: k::Term<ValueType>, types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>, names: k::Term<List<string::String>>, issues: k::Term<List<SignatureIssue>>,
) -> k::Term<AggregateRegistry> {
    if ReservedType(name) || TypeNameOccupied(name, scope) {
        Registry::Stopped("type-already-defined")
    } else {
        AddTypeShape(name, shape, types, scope, names, issues)
    }
}

#[k::function(total)]
fn AddTypeShape(
    name: k::Term<string::String>, shape: k::Term<ValueType>, types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>, names: k::Term<List<string::String>>, issues: k::Term<List<SignatureIssue>>,
) -> k::Term<AggregateRegistry> {
    Registry::Known(map::update(types, name, shape),
        map::update(scope, Qualified::Type(name), BoundName::Bound(BindingPlace::Type(), Expected::Fixed(shape), false)), names, issues)
}

#[k::function(total)]
fn RecordTypeFailure(
    name: k::Term<string::String>, reason: k::Term<string::String>, types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>, names: k::Term<List<string::String>>, issues: k::Term<List<SignatureIssue>>,
) -> k::Term<AggregateRegistry> {
    Registry::Known(types, scope, names, list::concat(issues, list::item(SignatureError::Rejected(name, reason))))
}

#[k::function(partial)]
fn RegisterRemainingDeclaration(
    source: k::Term<SourceProgram>, module: k::Term<string::String>, registry: k::Term<AggregateRegistry>,
) -> k::Term<AggregateRegistry>;

#[k::function(total)]
fn FinishCallableRegistration(types: k::Term<Map<string::String, ValueType>>,
    callables: k::Term<CallableRegistration>) -> k::Term<AggregateRegistry>;

k::equations! {
    for RegisterRemainingDeclaration;
    register_source_callable: (source, module, Registry::Known(types, scope, names, issues)) =>
        FinishCallableRegistration(types, RegisterModuleCallables(source, module, Callables::Registered(scope, names, issues)));
    #[k::equation(owise)]
    closed_declaration_pass: (_, _, registry) => registry;
}

k::equations! {
    for FinishCallableRegistration;
    keep_registered_callable: (types, Callables::Registered(scope, names, issues)) =>
        Registry::Known(types, scope, names, issues);
}

#[k::function(partial, internal)]
pub fn CheckAggregateFields(
    fields: k::Term<Fields>,
    scope: k::Term<Map<BindingName, Binding>>,
    members: k::Term<AggregateMembers>,
) -> k::Term<AggregateMembers>;

k::equations! {
    for CheckAggregateFields;
    next_field: (FieldList::FieldsMore(field, rest), scope, Members::Fields(names, fields)) =>
        CheckAggregateFields(rest, scope, CheckAggregateFields(field, scope, Members::Fields(names, fields)));
    trailing_field: (FieldList::FieldTrailing(field), scope, Members::Fields(names, fields)) =>
        CheckAggregateFields(field, scope, Members::Fields(names, fields));
    #[k::requires(set::contains(IdentifierText(name), names))]
    duplicate_field: (FieldSyntax::Field(name, _), _, Members::Fields(names, _)) => Members::Invalid("duplicate-struct-field");
    #[k::requires(!set::contains(IdentifierText(name), names))]
    record_field: (FieldSyntax::Field(name, annotation), scope, Members::Fields(names, fields)) =>
        AppendAggregateField(IdentifierText(name), ScopedAnnotation(annotation, scope), names, fields);
    #[k::equation(owise)]
    earlier_field_result: (_, _, members) => members;
}

#[k::function(total)]
fn AppendAggregateField(
    name: k::Term<string::String>, resolved: k::Term<AnnotationResolution>, names: k::Term<Set<string::String>>,
    fields: k::Term<List<RecordField>>,
) -> k::Term<AggregateMembers>;

k::equations! {
    for AppendAggregateField;
    resolved_field: (name, ResolvedAnnotation::Known(ty), names, fields) =>
        Members::Fields(set::union(names, set::item(name)), list::concat(fields, list::item(Field::Named(name, ty))));
    rejected_field_type: (_, ResolvedAnnotation::Rejected(reason), _, _) => Members::Invalid(reason);
    #[k::equation(owise)]
    unresolved_field_type: (_, _, _, _) => Members::Unresolved();
}

#[k::function(partial, internal)]
pub fn CheckAggregateVariants(
    variants: k::Term<Variants>,
    scope: k::Term<Map<BindingName, Binding>>,
    members: k::Term<AggregateMembers>,
) -> k::Term<AggregateMembers>;

#[k::function(total, internal)]
pub fn VariantName(
    variant: k::Term<starstream_syntax::aggregate::Variant>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn AppendVariant(
    variant: k::Term<starstream_syntax::aggregate::Variant>,
    scope: k::Term<Map<BindingName, Binding>>,
    name: k::Term<string::String>, names: k::Term<Set<string::String>>,
    variants: k::Term<List<EnumVariant>>,
) -> k::Term<AggregateMembers>;

#[k::function(total, internal)]
pub fn AppendRecordVariant(
    payload: k::Term<AggregateMembers>, name: k::Term<string::String>,
    names: k::Term<Set<string::String>>, variants: k::Term<List<EnumVariant>>,
) -> k::Term<AggregateMembers>;

#[k::function(total, internal)]
pub fn AddVariant(
    name: k::Term<string::String>, payload: k::Term<VariantPayload>,
    names: k::Term<Set<string::String>>, variants: k::Term<List<EnumVariant>>,
) -> k::Term<AggregateMembers> {
    Members::Variants(set::union(names, set::item(name)),
        list::concat(variants, list::item(Variant::Case(name, payload))))
}

k::equations! {
    for CheckAggregateVariants;
    next_variant: (VariantList::VariantsMore(variant, rest), scope, Members::Variants(names, variants)) =>
        CheckAggregateVariants(rest, scope, CheckAggregateVariants(variant, scope, Members::Variants(names, variants)));
    trailing_variant: (VariantList::VariantTrailing(variant), scope, Members::Variants(names, variants)) =>
        CheckAggregateVariants(variant, scope, Members::Variants(names, variants));
    #[k::equation(owise)]
    earlier_variant_result: (_, _, members) => members;
}

#[k::equation]
fn check_variant(
    variant: starstream_syntax::aggregate::Variant,
    scope: Map,
    names: Set,
    variants: List,
    k::term![CheckAggregateVariants(
        variant,
        scope,
        Members::Variants(names, variants)
    )]: k::Term<AggregateMembers>,
) -> k::Term<AggregateMembers> {
    kequal::ite(
        set::contains(VariantName(variant), names),
        Members::Invalid("duplicate-enum-variant"),
        AppendVariant(variant, scope, VariantName(variant), names, variants),
    )
}

k::equations! {
    for VariantName;
    unit_name: (VariantSyntax::UnitVariant(name)) => IdentifierText(name);
    tuple_name: (VariantSyntax::TupleVariant(name, _)) => IdentifierText(name);
    empty_tuple_name: (VariantSyntax::EmptyTupleVariant(name)) => IdentifierText(name);
    record_name: (VariantSyntax::StructVariant(name, _)) => IdentifierText(name);
    empty_record_name: (VariantSyntax::EmptyStructVariant(name)) => IdentifierText(name);
}

k::equations! {
    for AppendVariant;
    unit_payload: (VariantSyntax::UnitVariant(_), _, name, names, variants) =>
        AddVariant(name, Payload::Unit(), names, variants);
    tuple_payload: (VariantSyntax::TupleVariant(_, payload), scope, name, names, variants) =>
        AppendTupleVariant(ScopedTupleType(ResolveGenericArguments(payload, scope)), name, names, variants);
    empty_tuple_payload: (VariantSyntax::EmptyTupleVariant(_), _, name, names, variants) =>
        AddVariant(name, Payload::Tuple(TypeMembers::End()), names, variants);
    record_payload: (VariantSyntax::StructVariant(_, fields), scope, name, names, variants) =>
        AppendRecordVariant(CheckAggregateFields(fields, scope, Members::Fields(set::empty(), [])), name, names, variants);
    empty_record_payload: (VariantSyntax::EmptyStructVariant(_), _, name, names, variants) =>
        AddVariant(name, Payload::Record([]), names, variants);
}

k::equations! {
    for AppendRecordVariant;
    define_variant: (Members::Fields(_, fields), name, names, variants) =>
        AddVariant(name, Payload::Record(fields), names, variants);
    #[k::equation(owise)]
    invalid_payload: (payload, _, _, _) => payload;
}

#[k::function(total)]
fn AppendTupleVariant(
    resolution: k::Term<AnnotationResolution>, name: k::Term<string::String>,
    names: k::Term<Set<string::String>>, variants: k::Term<List<EnumVariant>>,
) -> k::Term<AggregateMembers>;

k::equations! {
    for AppendTupleVariant;
    checked_tuple_variant: (ResolvedAnnotation::Known(AggregateType::Tuple(payload)), name, names, variants) =>
        AddVariant(name, Payload::Tuple(payload), names, variants);
    rejected_tuple_variant: (ResolvedAnnotation::Rejected(reason), _, _, _) => Members::Invalid(reason);
    #[k::equation(owise)]
    unresolved_tuple_variant: (_, _, _, _) => Members::Unresolved();
}
