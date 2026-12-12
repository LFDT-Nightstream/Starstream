//! Register aggregate declarations and resolve their structural types in declaration order.

use crate::abi::{
    AbiCheck, BindAbiIdentity, CheckAbiSignatures, CheckedAbiSignatures, RegisterAbi,
};
use crate::abi_constants::AbiConstant;
use crate::annotations::{
    AnnotationResolution, DeclaredRecordBinding, DeclaredTupleTail, DeclaredTypeBinding,
    ResolvedAnnotation, ScopedAggregateFieldAnnotation, TypeNameOccupied,
};
#[cfg(not(typecheck_mode = "graph"))]
use crate::calls::UniqueFunctionNames;
use crate::calls::{
    CallableRegistration, Callables, PreludeTypeBindings, RegisterModuleCallables, SignatureError,
    SignatureIssue,
};
use crate::names::IdentifierText;
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Qualified};
use crate::qualified::OwnsNamespace;
use crate::resource_scope::{
    RegisterResourceCallables, RegisterResourceNominal, ResourcePublicSignatures,
};
use crate::types::{
    Expected, RecordFieldLayout, RefMembers, SourceEnumPayload, SourceEnumVariant, SourceField,
    SourcePayload, SourceRecordField, SourceVariant, TypeRef,
};
use k::builtin::{Bool, List, Map, Set, list, map, set, string};
use starstream_syntax::abi::AbiDeclaration;
use starstream_syntax::aggregate::{
    Aggregate, FieldList, FieldSyntax, Fields, VariantList, VariantSyntax, Variants,
};
use starstream_syntax::{SourceDeclarations, SourceIdentifier, SourceProgram};
use starstream_syntax::{token::Token, utxo::Utxo};
use starstream_typed_ast::aggregate::{EnumVariant, Field, Payload, Variant, VariantPayload};
use starstream_typed_ast::call::{DeclId, DeclKind, DeclarationId};
use starstream_typed_ast::value_type::{
    AggregateType, Members as TypeMembers, Representation, ValueType,
};

k::sorts! { AggregateRegistry; AggregateMembers; }

#[k::constructors(sort = AggregateRegistry, result = k::KResult, internal)]
pub enum Registry {
    #[k::syntax("#registeredTypes({types}, {scope}, {names}, {issues}, {constants}, {nominal})")]
    Known {
        types: Map<string::String, ValueType>,
        scope: Map<BindingName, Binding>,
        names: List<string::String>,
        issues: List<SignatureIssue>,
        constants: List<AbiConstant>,
        nominal: Map<BindingName, Binding>,
    },
    #[k::syntax("#stopAggregateRegistration({reason})")]
    Stopped { reason: string::String },
    #[k::syntax("#deferAggregateRegistration({reason})")]
    Deferred { reason: string::String },
}

#[k::constructors(sort = AggregateMembers, result = k::KResult, internal)]
pub enum Members {
    #[k::syntax("#aggregateFields({names}, {fields})")]
    Fields {
        names: Set<string::String>,
        fields: List<SourceRecordField>,
    },
    #[k::syntax("#aggregateVariants({names}, {variants})")]
    Variants {
        names: Set<string::String>,
        variants: List<SourceEnumVariant>,
    },
    #[k::syntax("#invalidAggregateMembers({reason})")]
    Invalid { reason: string::String },
}

#[k::function(partial, internal)]
pub fn ImportTypeScope() -> k::Term<Map<BindingName, Binding>> {
    map::update(
        map::update(
            PreludeTypeBindings(),
            Qualified::Type("Utxo"),
            BoundName::Bound(
                BindingPlace::Type(),
                Expected::Fixed(AggregateType::AnyUtxo()),
                false,
            ),
        ),
        Qualified::Type("Token"),
        BoundName::Bound(
            BindingPlace::Type(),
            Expected::Fixed(AggregateType::AnyToken()),
            false,
        ),
    )
}

#[cfg(not(typecheck_mode = "graph"))]
#[k::function(partial, internal)]
pub fn RegisteredAggregates(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry> {
    if UniqueFunctionNames(source) {
        RegisterAggregates(
            source,
            module,
            Registry::Known(map::empty(), scope, [], [], [], map::empty()),
        )
    } else {
        Registry::Stopped("function-already-defined")
    }
}

#[cfg(typecheck_mode = "graph")]
#[k::function(partial, internal)]
pub fn RegisteredGraphAggregates(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry> {
    RegisterAggregates(
        source,
        module,
        Registry::Known(map::empty(), scope, [], [], [], nominal),
    )
}

#[k::function(total, internal)]
pub fn ReservedType(name: k::Term<string::String>) -> k::Term<Bool> {
    set::contains(
        name,
        set::from_list([
            "bool", "i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64", "Option", "Result",
        ]),
    )
}

#[k::function(partial, internal)]
pub fn RegisterAggregates(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
    registry: k::Term<AggregateRegistry>,
) -> k::Term<AggregateRegistry>;

#[k::function(partial, internal)]
pub fn RegisterAggregate(
    name: k::Term<SourceIdentifier>,
    module: k::Term<string::String>,
    members: k::Term<AggregateMembers>,
    types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>,
    names: k::Term<List<string::String>>,
    issues: k::Term<List<SignatureIssue>>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry>;

#[k::function(total)]
fn RegisterAbiResult(
    name: k::Term<string::String>,
    module: k::Term<string::String>,
    checked: k::Term<CheckedAbiSignatures>,
    types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>,
    names: k::Term<List<string::String>>,
    issues: k::Term<List<SignatureIssue>>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry>;

k::equations! {
    for RegisterAggregates;
    aggregate_declarations: (SourceDeclarations::More(head, rest), module, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RegisterAggregates(rest, module, RegisterAggregates(head, module, Registry::Known(types, scope, names, issues, constants, nominal)));
    #[k::requires(string::eq(IdentifierText(name), "Token"))]
    reserved_abi: (AbiDeclaration::Declare(name, _), _, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RecordTypeFailure(IdentifierText(name), "reserved-abi-name", types, scope, names, issues, constants, nominal);
    #[k::requires(string::ne(IdentifierText(name), "Token"))]
    register_abi: (AbiDeclaration::Declare(name, signatures), module, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RegisterAbiResult(IdentifierText(name), module, CheckAbiSignatures(signatures, IdentifierText(name), scope), types, scope, names, issues, constants, nominal);
    #[k::requires(string::eq(IdentifierText(name), "Token"))]
    reserved_empty_abi: (AbiDeclaration::EmptyAbi(name), _, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RecordTypeFailure(IdentifierText(name), "reserved-abi-name", types, scope, names, issues, constants, nominal);
    #[k::requires(string::ne(IdentifierText(name), "Token"))]
    register_empty_abi: (AbiDeclaration::EmptyAbi(name), module, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RegisterAbiResult(IdentifierText(name), module, AbiCheck::Ready([], []), types, scope, names, issues, constants, nominal);
    register_utxo_type: (declaration @ Utxo::Declaration(name, _), module, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RegisterResourceShape(declaration, DeclId::Declared(module, DeclKind::Utxo(), IdentifierText(name)), types, scope, names, issues, constants, nominal);
    register_empty_utxo_type: (declaration @ Utxo::EmptyUtxo(name), module, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RegisterResourceShape(declaration, DeclId::Declared(module, DeclKind::Utxo(), IdentifierText(name)), types, scope, names, issues, constants, nominal);
    register_token_type: (declaration @ Token::Token(_, name, _), module, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RegisterResourceShape(declaration, DeclId::Declared(module, DeclKind::Token(), IdentifierText(name)), types, scope, names, issues, constants, nominal);
    register_struct: (Aggregate::Struct(name, fields), module, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RegisterAggregate(name, module, CheckAggregateFields(fields, scope, true, Members::Fields(set::empty(), [])), types, scope, names, issues, constants, nominal);
    register_enum: (Aggregate::Enum(name, variants), module, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RegisterAggregate(name, module, CheckAggregateVariants(variants, scope, Members::Variants(set::empty(), [])), types, scope, names, issues, constants, nominal);
    register_empty_struct: (Aggregate::EmptyStruct(name), module, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RegisterAggregate(name, module, Members::Fields(set::empty(), []), types, scope, names, issues, constants, nominal);
    register_empty_enum: (Aggregate::EmptyEnum(name), module, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RegisterAggregate(name, module, Members::Variants(set::empty(), []), types, scope, names, issues, constants, nominal);
    #[k::equation(owise)]
    remaining_declaration: (source, module, registry) => RegisterRemainingDeclaration(source, module, registry);
}

k::equations! {
    for RegisterAbiResult;
    rejected_abi_members: (name, _, AbiCheck::Rejected(reason, declared), types, scope, names, issues, constants, nominal) =>
        RecordTypeFailure(name, reason, types, scope, names, issues, list::concat(constants, declared), nominal);
    unsupported_abi_members: (_, _, AbiCheck::Unsupported(), _, _, _, _, _, _) => Registry::Deferred("abi-signature");
    checked_abi_name: (name, module, AbiCheck::Ready(methods, declared), types, scope, names, issues, constants, nominal) =>
        PublishAbiType(ReservedType(name) || TypeNameOccupied(name, scope), name, module, methods, types, scope, names, issues, list::concat(constants, declared), nominal);
}

#[k::function(total)]
fn PublishAbiType(
    occupied: k::Term<Bool>,
    name: k::Term<string::String>,
    module: k::Term<string::String>,
    methods: k::Term<List<starstream_typed_ast::abi::TypedAbiMethod>>,
    types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>,
    names: k::Term<List<string::String>>,
    issues: k::Term<List<SignatureIssue>>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry>;

k::equations! {
    for PublishAbiType;
    occupied_abi_name: (true, name, _, _, types, scope, names, issues, constants, nominal) => RecordTypeFailure(name, "type-already-defined", types, scope, names, issues, constants, nominal);
    available_abi_name: (false, name, module, methods, types, scope, names, issues, constants, nominal) =>
        Registry::Known(types, RegisterAbi(methods, DeclId::Declared(module, DeclKind::Abi(), name), name, scope),
            names, issues, constants, BindAbiIdentity(methods, DeclId::Declared(module, DeclKind::Abi(), name), nominal));
}

k::equations! {
    for RegisterAggregate;
    invalid_members: (name, _, Members::Invalid(reason), types, scope, names, issues, constants, nominal) => RecordTypeFailure(IdentifierText(name), reason, types, scope, names, issues, constants, nominal);
    record: (name, _, Members::Fields(_, fields), types, scope, names, issues, constants, nominal) =>
        RegisterDeclaredShape(IdentifierText(name), AggregateType::Record(RecordFieldLayout(fields)),
            DeclaredRecordBinding(IdentifierText(name), fields), types, scope, names, issues, constants, nominal);
    variants: (name, module, Members::Variants(_, variants), types, scope, names, issues, constants, nominal) =>
        RegisterEnumShape(IdentifierText(name), module, variants, types, scope, names, issues, constants, nominal);
}

#[k::function(partial)]
fn RegisterEnumShape(
    name: k::Term<string::String>,
    module: k::Term<string::String>,
    variants: k::Term<List<SourceEnumVariant>>,
    types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>,
    names: k::Term<List<string::String>>,
    issues: k::Term<List<SignatureIssue>>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry> {
    if ReservedType(name) || TypeNameOccupied(name, scope) {
        RecordTypeFailure(
            name,
            "type-already-defined",
            types,
            scope,
            names,
            issues,
            constants,
            nominal,
        )
    } else {
        let owner = DeclId::Declared(module, DeclKind::Enum(), name);
        let shape = AggregateType::Enum(Representation::Variant(), DeclaredEnumLayout(variants));
        let binding = BoundName::Bound(
            BindingPlace::EnumDeclaration(owner),
            Expected::DeclaredEnum(owner, shape, variants),
            false,
        );
        PublishEnumNamespace(
            name,
            owner,
            binding,
            OwnsNamespace(name, scope),
            AddDeclaredShape(
                name, shape, binding, types, scope, names, issues, constants, nominal,
            ),
        )
    }
}

#[k::function(total)]
fn DeclaredEnumLayout(variants: k::Term<List<SourceEnumVariant>>) -> k::Term<List<EnumVariant>>;

#[k::function(total)]
fn DeclaredPayloadLayout(payload: k::Term<SourceEnumPayload>) -> k::Term<VariantPayload>;

k::equations! {
    for DeclaredEnumLayout;
    next_declared_variant_layout: ([SourceVariant::Case(name, payload), rest @ ..]) =>
        list::concat(list::item(Variant::Case(name, DeclaredPayloadLayout(payload))), DeclaredEnumLayout(rest));
    no_declared_variant_layouts: ([]) => [];
}

k::equations! {
    for DeclaredPayloadLayout;
    unit_source_variant_layout: (SourcePayload::Unit()) => Payload::Unit();
    positional_source_variant_layout: (SourcePayload::Tuple(_, layout)) => Payload::Tuple(layout);
    named_source_variant_layout: (SourcePayload::Record(fields)) => Payload::Record(RecordFieldLayout(fields));
}

#[k::function(partial)]
fn PublishEnumNamespace(
    name: k::Term<string::String>,
    owner: k::Term<DeclarationId>,
    binding: k::Term<Binding>,
    namespace_taken: k::Term<Bool>,
    registry: k::Term<AggregateRegistry>,
) -> k::Term<AggregateRegistry>;

k::equations! {
    for PublishEnumNamespace;
    conflicting_enum_namespace: (name, _, _, true, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RecordTypeFailure(name, "duplicate-module-namespace", types, scope, names, issues, constants, nominal);
    publish_variant_namespace: (_, owner, binding, false, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        Registry::Known(types, map::update(scope, Qualified::ConstructorNamespace(owner), binding), names, issues, constants, nominal);
}

#[k::function(total)]
fn RegisterDeclaredShape(
    name: k::Term<string::String>,
    shape: k::Term<ValueType>,
    binding: k::Term<Binding>,
    types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>,
    names: k::Term<List<string::String>>,
    issues: k::Term<List<SignatureIssue>>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry> {
    if ReservedType(name) || TypeNameOccupied(name, scope) {
        RecordTypeFailure(
            name,
            "type-already-defined",
            types,
            scope,
            names,
            issues,
            constants,
            nominal,
        )
    } else {
        AddDeclaredShape(
            name, shape, binding, types, scope, names, issues, constants, nominal,
        )
    }
}

#[k::function(partial)]
fn RegisterResourceShape(
    declaration: k::Term<SourceProgram>,
    owner: k::Term<DeclarationId>,
    types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>,
    names: k::Term<List<string::String>>,
    issues: k::Term<List<SignatureIssue>>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry>;

k::equations! {
    for RegisterResourceShape;
    source_resource: (declaration, owner @ DeclId::Declared(_, _, name), types, scope, names, issues, constants, nominal) =>
        FinishPublicSignatures(ResourcePublicSignatures(declaration, owner, scope),
            ReservedType(name) || TypeNameOccupied(name, scope), declaration, owner,
            Registry::Known(types, scope, names, issues, constants, nominal));
}

#[k::function(partial)]
fn FinishPublicSignatures(
    signatures: k::Term<CallableRegistration>,
    occupied: k::Term<Bool>,
    declaration: k::Term<SourceProgram>,
    owner: k::Term<DeclarationId>,
    registry: k::Term<AggregateRegistry>,
) -> k::Term<AggregateRegistry>;

k::equations! {
    for FinishPublicSignatures;
    rejected_public_signatures: (Callables::Registered(_, _, [issue, rest @ ..]), _, _, _, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        Registry::Known(types, scope, names, list::concat(issues, list::concat(list::item(issue), rest)), constants, nominal);
    checked_public_signatures: (Callables::Registered(methods, _, []), occupied, declaration, owner, registry) =>
        RegisterResourceType(occupied, declaration, owner, methods, registry);
}

#[k::function(partial)]
fn RegisterResourceType(
    occupied: k::Term<Bool>,
    declaration: k::Term<SourceProgram>,
    owner: k::Term<DeclarationId>,
    methods: k::Term<Map<BindingName, Binding>>,
    registry: k::Term<AggregateRegistry>,
) -> k::Term<AggregateRegistry>;

k::equations! {
    for RegisterResourceType;
    occupied_resource_name: (true, _, DeclId::Declared(_, _, name), _, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RecordTypeFailure(name, "type-already-defined", types, scope, names, issues, constants, nominal);
    new_utxo_type: (false, declaration, owner @ DeclId::Declared(_, DeclKind::Utxo(), name), methods,
        Registry::Known(types, scope, names, issues, constants, nominal)) =>
        BindResourceMembers(declaration, owner, OwnsNamespace(name, scope),
            AddTypeShape(name, AggregateType::Resource(owner), types, map::update_all(scope, methods), names, issues, constants, map::update_all(nominal, methods)));
    new_token_type: (false, declaration, owner @ DeclId::Declared(_, DeclKind::Token(), name), _,
        Registry::Known(types, scope, names, issues, constants, nominal)) =>
        BindResourceMembers(declaration, owner, OwnsNamespace(name, scope),
            AddTypeShape(name, AggregateType::ConcreteToken(owner), types, scope, names, issues, constants, nominal));
}

#[k::function(partial)]
fn BindResourceMembers(
    declaration: k::Term<SourceProgram>,
    owner: k::Term<DeclarationId>,
    namespace_taken: k::Term<Bool>,
    registry: k::Term<AggregateRegistry>,
) -> k::Term<AggregateRegistry>;

k::equations! {
    for BindResourceMembers;
    registered_resource: (declaration, owner, namespace_taken, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        RegisterResourceConstructors(declaration, owner, namespace_taken, types, Callables::Registered(scope, names, issues),
            constants, RegisterResourceNominal(declaration, owner, scope, nominal));
}

#[k::function(partial)]
fn RegisterResourceConstructors(
    declaration: k::Term<SourceProgram>,
    owner: k::Term<DeclarationId>,
    namespace_taken: k::Term<Bool>,
    types: k::Term<Map<string::String, ValueType>>,
    registration: k::Term<CallableRegistration>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry> {
    FinishResourceRegistration(
        owner,
        namespace_taken,
        types,
        RegisterResourceCallables(declaration, owner, registration, nominal),
        constants,
        nominal,
    )
}

#[k::function(partial)]
fn FinishResourceRegistration(
    owner: k::Term<DeclarationId>,
    namespace_taken: k::Term<Bool>,
    types: k::Term<Map<string::String, ValueType>>,
    registration: k::Term<CallableRegistration>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry>;

k::equations! {
    for FinishResourceRegistration;
    // Constructor annotation and duplicate checks run before namespace publication.
    #[k::requires(map::in_keys(Qualified::ConstructorNamespace(owner), scope))]
    constructor_namespace_collision: (owner @ DeclId::Declared(_, _, name), true, types, Callables::Registered(scope, names, issues), constants, nominal) =>
        RecordTypeFailure(name, "duplicate-module-namespace", types,
            map::remove(scope, Qualified::ConstructorNamespace(owner)), names, issues, constants, nominal);
    #[k::equation(owise)]
    publish_resource_members: (_, _, types, registration, constants, nominal) =>
        FinishCallableRegistration(types, registration, constants, nominal);
}

#[k::function(total)]
fn AddTypeShape(
    name: k::Term<string::String>,
    shape: k::Term<ValueType>,
    types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>,
    names: k::Term<List<string::String>>,
    issues: k::Term<List<SignatureIssue>>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry> {
    AddDeclaredShape(
        name,
        shape,
        DeclaredTypeBinding(shape),
        types,
        scope,
        names,
        issues,
        constants,
        nominal,
    )
}

#[k::function(total)]
fn AddDeclaredShape(
    name: k::Term<string::String>,
    shape: k::Term<ValueType>,
    binding: k::Term<Binding>,
    types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>,
    names: k::Term<List<string::String>>,
    issues: k::Term<List<SignatureIssue>>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry> {
    Registry::Known(
        map::update(types, name, shape),
        map::update(scope, Qualified::Type(name), binding),
        names,
        issues,
        constants,
        nominal,
    )
}

#[k::function(total)]
fn RecordTypeFailure(
    name: k::Term<string::String>,
    reason: k::Term<string::String>,
    types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>,
    names: k::Term<List<string::String>>,
    issues: k::Term<List<SignatureIssue>>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry> {
    Registry::Known(
        types,
        scope,
        names,
        list::concat(issues, list::item(SignatureError::Rejected(name, reason))),
        constants,
        nominal,
    )
}

#[k::function(partial)]
fn RegisterRemainingDeclaration(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
    registry: k::Term<AggregateRegistry>,
) -> k::Term<AggregateRegistry>;

#[k::function(total)]
fn FinishCallableRegistration(
    types: k::Term<Map<string::String, ValueType>>,
    callables: k::Term<CallableRegistration>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AggregateRegistry>;

k::equations! {
    for RegisterRemainingDeclaration;
    register_source_callable: (source, module, Registry::Known(types, scope, names, issues, constants, nominal)) =>
        FinishCallableRegistration(types, RegisterModuleCallables(
            source, module, Callables::Registered(scope, names, issues)), constants, nominal);
    #[k::equation(owise)]
    closed_declaration_pass: (_, _, registry) => registry;
}

k::equations! {
    for FinishCallableRegistration;
    keep_registered_callable: (types, Callables::Registered(scope, names, issues), constants, nominal) =>
        Registry::Known(types, scope, names, issues, constants, nominal);
}

#[k::function(partial, internal)]
pub fn CheckAggregateFields(
    fields: k::Term<Fields>,
    scope: k::Term<Map<BindingName, Binding>>,
    record_field: k::Term<Bool>,
    members: k::Term<AggregateMembers>,
) -> k::Term<AggregateMembers>;

k::equations! {
    for CheckAggregateFields;
    next_field: (FieldList::FieldsMore(field, rest), scope, record_field, Members::Fields(names, fields)) =>
        CheckAggregateFields(rest, scope, record_field, CheckAggregateFields(field, scope, record_field, Members::Fields(names, fields)));
    trailing_field: (FieldList::FieldTrailing(field), scope, record_field, Members::Fields(names, fields)) =>
        CheckAggregateFields(field, scope, record_field, Members::Fields(names, fields));
    #[k::requires(set::contains(IdentifierText(name), names))]
    duplicate_field: (FieldSyntax::Field(name, _), _, _, Members::Fields(names, _)) => Members::Invalid("duplicate-struct-field");
    #[k::requires(!set::contains(IdentifierText(name), names))]
    record_field: (FieldSyntax::Field(name, annotation), scope, record_field, Members::Fields(names, fields)) =>
        AppendAggregateField(IdentifierText(name), ScopedAggregateFieldAnnotation(annotation, scope, record_field),
            annotation, scope, names, fields);
    #[k::equation(owise)]
    earlier_field_result: (_, _, _, members) => members;
}

#[k::function(partial)]
fn AppendAggregateField(
    name: k::Term<string::String>,
    resolved: k::Term<AnnotationResolution>,
    written: k::Term<starstream_syntax::TypeAnnotation>,
    scope: k::Term<Map<BindingName, Binding>>,
    names: k::Term<Set<string::String>>,
    fields: k::Term<List<SourceRecordField>>,
) -> k::Term<AggregateMembers>;

k::equations! {
    for AppendAggregateField;
    resolved_field: (name, ResolvedAnnotation::Known(ty), written, scope, names, fields) =>
        Members::Fields(set::union(names, set::item(name)),
            list::concat(fields, list::item(KnownSourceField(name, ty, crate::annotations::ScopedKnownTypeReference(written, ty, scope)))));
    resolved_nested_source_record_field: (label, ResolvedAnnotation::NamedRecord(name, nested, _), _, _, names, fields) =>
        Members::Fields(set::union(names, set::item(label)), list::concat(fields, list::item(SourceField::Record(label, name, nested))));
    resolved_source_tuple_field: (label, ResolvedAnnotation::SourceTuple(members, layout), _, _, names, fields) =>
        Members::Fields(set::union(names, set::item(label)), list::concat(fields, list::item(SourceField::Tuple(label, members, layout))));
    resolved_source_enum_field: (label, ResolvedAnnotation::DeclaredEnum(reference, layout), _, _, names, fields) =>
        Members::Fields(set::union(names, set::item(label)), list::concat(fields, list::item(SourceField::Enum(label, reference, layout))));
    rejected_field_type: (_, ResolvedAnnotation::Rejected(reason), _, _, _, _) => Members::Invalid(reason);
}

#[k::function(total)]
fn KnownSourceField(
    name: k::Term<string::String>,
    layout: k::Term<ValueType>,
    reference: k::Term<TypeRef>,
) -> k::Term<SourceRecordField>;

k::equations! {
    for KnownSourceField;
    preserve_prelude_field_arguments: (name, layout, reference @ Expected::PreludeEnum(_, _)) =>
        SourceField::Enum(name, reference, layout);
    #[k::equation(owise)]
    structural_source_field: (name, layout, _) => Field::Named(name, layout);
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
    name: k::Term<string::String>,
    names: k::Term<Set<string::String>>,
    variants: k::Term<List<SourceEnumVariant>>,
) -> k::Term<AggregateMembers>;

#[k::function(total, internal)]
pub fn AppendRecordVariant(
    payload: k::Term<AggregateMembers>,
    name: k::Term<string::String>,
    names: k::Term<Set<string::String>>,
    variants: k::Term<List<SourceEnumVariant>>,
) -> k::Term<AggregateMembers>;

#[k::function(total, internal)]
pub fn AddVariant(
    name: k::Term<string::String>,
    payload: k::Term<SourceEnumPayload>,
    names: k::Term<Set<string::String>>,
    variants: k::Term<List<SourceEnumVariant>>,
) -> k::Term<AggregateMembers> {
    Members::Variants(
        set::union(names, set::item(name)),
        list::concat(variants, list::item(SourceVariant::Case(name, payload))),
    )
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
#[k::requires(set::contains(VariantName(variant), names))]
fn duplicate_variant(
    variant: starstream_syntax::aggregate::Variant,
    names: Set,
    k::term![CheckAggregateVariants(
        variant,
        _,
        Members::Variants(names, _)
    )]: k::Term<AggregateMembers>,
) -> k::Term<AggregateMembers> {
    Members::Invalid("duplicate-enum-variant")
}

#[k::equation]
#[k::requires(!set::contains(VariantName(variant), names))]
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
    AppendVariant(variant, scope, VariantName(variant), names, variants)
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
        AddVariant(name, SourcePayload::Unit(), names, variants);
    tuple_payload: (VariantSyntax::TupleVariant(_, payload), scope, name, names, variants) =>
        AppendTupleVariant(DeclaredTupleTail(payload, scope), name, names, variants);
    empty_tuple_payload: (VariantSyntax::EmptyTupleVariant(_), _, name, names, variants) =>
        AddVariant(name, SourcePayload::Tuple(RefMembers::End(), TypeMembers::End()), names, variants);
    record_payload: (VariantSyntax::StructVariant(_, fields), scope, name, names, variants) =>
        AppendRecordVariant(CheckAggregateFields(fields, scope, true, Members::Fields(set::empty(), [])), name, names, variants);
    empty_record_payload: (VariantSyntax::EmptyStructVariant(_), _, name, names, variants) =>
        AddVariant(name, SourcePayload::Record([]), names, variants);
}

k::equations! {
    for AppendRecordVariant;
    define_variant: (Members::Fields(_, fields), name, names, variants) =>
        AddVariant(name, SourcePayload::Record(fields), names, variants);
    #[k::equation(owise)]
    invalid_payload: (payload, _, _, _) => payload;
}

#[k::function(
    total,
    underspecified = "DeclaredTupleTail returns SourceTuple, Rejected, or Unsupported"
)]
fn AppendTupleVariant(
    resolution: k::Term<AnnotationResolution>,
    name: k::Term<string::String>,
    names: k::Term<Set<string::String>>,
    variants: k::Term<List<SourceEnumVariant>>,
) -> k::Term<AggregateMembers>;

k::equations! {
    for AppendTupleVariant;
    checked_tuple_variant: (ResolvedAnnotation::SourceTuple(members, layout), name, names, variants) =>
        AddVariant(name, SourcePayload::Tuple(members, layout), names, variants);
    rejected_tuple_variant: (ResolvedAnnotation::Rejected(reason), _, _, _) => Members::Invalid(reason);
}
