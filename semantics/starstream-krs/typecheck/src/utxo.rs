//! Check UTXO storage, methods, and constructor continuations against their ABI scope.

use crate::abi::{AbiMethodNames, AbiMethodTable, ImplementedAbis};
use crate::annotations::{Annotated, AnnotationResolution, ResolvedAnnotation, ScopedAnnotation};
use crate::artifact::{BodyCheck, BodyReport, CheckBracedBodyReportIn, CheckedBody, CheckedBodyReport};
use crate::calls::BindFunction;
use crate::declaration::{DeclarationCheck, DefinitionResult, MemberWarning, MemberWarnings, WarningGroup};
use crate::invoke::FindBinding;
use crate::names::{IdentifierOrigin, IdentifierText};
use crate::parameters::{
    CheckResourceParameters, CheckedParameters, FormalAnnotationsResolved, ParameterCheck, ParameterTypes,
};
use crate::plan::{
    Binding, BindingName, BindingPlace, BoundName, Mode, Pending, Plan, Qualified,
};
use crate::resource_scope::{HasWrittenResourceResult, MemberFunction, ReadResourceFunction, ResourceFunction, UniquePublicMethodNames};
use crate::types::{AttributeProblem, CheckProblem, Expected, Problem};
use crate::validate::SupportsStoredValue;
use k::builtin::{Bool, Int, List, Map, Set, kequal, list, map, set, string};
use starstream_syntax::abi::{
    AbiImplementation, AbiImplementations, ImplementationList,
    YieldAbiList, YieldAbis,
};
use starstream_syntax::utxo::{
    Member, StorageFields, UtxoFields, UtxoMember, UtxoMemberList, UtxoMembers,
};
use starstream_syntax::{Block, BracedBlock, SourceIdentifier, TypeAnnotation};
use starstream_typed_ast::abi::{AbiMethod, TypedAbiMethod};
use starstream_typed_ast::call::{Callee, DeclId, DeclarationId, Origin, SourceOrigin};
use starstream_typed_ast::utxo::{
    ResourceMethod, StorageField, TypedResourceMethod, TypedStorageField, TypedUtxoPart, UtxoPart,
};
use starstream_typed_ast::structural_type::{StructuralType, StructuralTypes};
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{Body as TypedBlock, Definition, Expr, ResultType, TypedParameter};

k::sorts! {
    CheckedFields;
    UtxoScope;
    UtxoContents;
    CheckedParts;
    CheckedMethods;
}
#[k::constructors(sort = CheckedFields, result = k::KResult, internal)]
pub enum FieldsCheck {
    #[k::syntax("#checkedFields({fields}, {bindings})")]
    Ready {
        fields: List<TypedStorageField>,
        bindings: Map<BindingName, Binding>,
    },
    #[k::syntax("#rejectedFields({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedFields")]
    Unsupported(),
}

#[k::constructors(sort = CheckedParts, result = k::KResult, internal)]
pub enum PartsCheck {
    #[k::syntax("#reportedParts({result}, {warnings})")]
    Reported { result: CheckedParts, warnings: List<MemberWarnings> },
    #[k::syntax("#checkedUtxoParts({parts})")]
    Ready { parts: List<TypedUtxoPart> },
    #[k::syntax("#rejectedUtxoPartBody({reason})")]
    BodyRejected { reason: crate::types::CheckProblem },
    #[k::syntax("#rejectedUtxoParts({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedUtxoParts({reason})")]
    Unsupported { reason: string::String },
}

#[k::constructors(sort = CheckedMethods, result = k::KResult, internal)]
pub enum MethodsCheck {
    #[k::syntax("#reportedUtxoMethods({result}, {warnings})")]
    Reported { result: CheckedMethods, warnings: List<MemberWarnings> },
    #[k::syntax("#checkedUtxoMethods({methods}, {name_origins})")]
    Ready {
        methods: List<TypedResourceMethod>,
        name_origins: List<SourceOrigin>,
    },
    #[k::syntax("#rejectedUtxoMethodBody({reason})")]
    BodyRejected { reason: crate::types::CheckProblem },
    #[k::syntax("#rejectedUtxoMethods({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedUtxoMethods({reason})")]
    Unsupported { reason: string::String },
}

#[k::function(partial, internal)]
pub fn CheckFields(
    fields: k::Term<UtxoFields>,
    scope: k::Term<Map<BindingName, Binding>>,
    result: k::Term<CheckedFields>,
) -> k::Term<CheckedFields>;

#[k::function(partial, internal)]
pub fn AddField(
    name: k::Term<SourceIdentifier>,
    ty: k::Term<TypeAnnotation>,
    scope: k::Term<Map<BindingName, Binding>>,
    result: k::Term<CheckedFields>,
) -> k::Term<CheckedFields>;

k::equations! {
    for CheckFields;
    next_field: (StorageFields::Another(name, ty, rest), scope, fields) => CheckFields(rest, scope, AddField(name, ty, scope, fields));
    last_field: (StorageFields::Last(name, ty), scope, fields) => AddField(name, ty, scope, fields);
}

k::equations! {
    for AddField;
    rejected_field: (_, _, _, FieldsCheck::Rejected(reason)) => FieldsCheck::Rejected(reason);
    unsupported_field: (_, _, _, FieldsCheck::Unsupported()) => FieldsCheck::Unsupported();
    #[k::requires(HasStorageField(fields, IdentifierText(name)))]
    duplicate_field: (name, _, _, FieldsCheck::Ready(fields, _)) =>
        FieldsCheck::Rejected("duplicate-storage-field");
    #[k::requires(!HasStorageField(fields, IdentifierText(name)))]
    checked_field_annotation: (name, annotation, scope, FieldsCheck::Ready(fields, bindings)) =>
        StoreAnnotatedField(IdentifierText(name), ScopedAnnotation(annotation, scope), fields, bindings);
}

#[k::function(total)]
fn StoreAnnotatedField(
    name: k::Term<string::String>, annotation: k::Term<AnnotationResolution>, fields: k::Term<List<TypedStorageField>>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<CheckedFields>;

k::equations! {
    for StoreAnnotatedField;
    known_storage_annotation: (name, ResolvedAnnotation::Known(ty), fields, bindings) =>
        StoreField(name, ty, fields, bindings);
    #[k::equation(owise)]
    unsupported_storage_annotation: (_, _, _, _) => FieldsCheck::Unsupported();
}

#[k::function(partial)]
fn HasStorageField(fields: k::Term<List<TypedStorageField>>, name: k::Term<string::String>) -> k::Term<Bool>;

k::equations! {
    for HasStorageField;
    #[k::requires(string::eq(name, field))]
    storage_field_found: ([StorageField::Field(field, _), _rest @ ..], name) => true;
    #[k::requires(string::ne(name, field))]
    later_storage_field: ([StorageField::Field(field, _), rest @ ..], name) => HasStorageField(rest, name);
    storage_field_absent: ([], _) => false;
}

#[k::function(total, internal)]
pub fn StoreField(
    name: k::Term<string::String>, ty: k::Term<ValueType>, fields: k::Term<List<TypedStorageField>>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<CheckedFields> {
    if SupportsStoredValue(ty) {
        FieldsCheck::Ready(list::concat(fields, list::item(StorageField::Field(name, ty))),
            map::update(bindings, name, BoundName::Bound(BindingPlace::Storage(name), Expected::Fixed(ty), true)))
    } else {
        FieldsCheck::Unsupported()
    }
}

#[k::constructors(sort = UtxoScope, result = k::KResult, internal)]
pub enum UtxoCheckScope {
    #[k::syntax("#utxoScope({owner}, {implemented}, {outer})")]
    Context {
        owner: DeclarationId,
        implemented: Set<DeclarationId>,
        outer: Map<BindingName, Binding>,
    },
}

#[k::constructors(sort = UtxoContents, result = k::KResult, internal)]
pub enum UtxoCheck {
    #[k::syntax("#reportedUtxo({result}, {warnings})")]
    Reported { result: UtxoContents, warnings: List<MemberWarnings> },
    #[k::syntax("#utxoContents({fields}, {lexical}, {parts})")]
    Collected {
        fields: List<TypedStorageField>,
        lexical: Map<BindingName, Binding>,
        parts: List<TypedUtxoPart>,
    },
    #[k::syntax("#rejectedUtxoBody({reason})")]
    BodyRejected { reason: crate::types::CheckProblem },
    #[k::syntax("#rejectedUtxoContents({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedUtxoContents({reason})")]
    Unsupported { reason: string::String },
}

#[k::function(partial, internal)]
pub fn CheckUtxo(
    name: k::Term<SourceIdentifier>,
    members: k::Term<UtxoMembers>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<DefinitionResult> {
    if UniquePublicMethodNames(members) {
        PublishUtxo(IdentifierText(name), CheckUtxoMembers(members,
            UtxoCheckScope::Context(RegisteredUtxoIdentity(FindBinding(scope, Qualified::Type(IdentifierText(name)))),
                ImplementedAbis(members, scope, set::empty()), scope),
            UtxoCheck::Collected([], map::empty(), [])))
    } else {
        DeclarationCheck::Rejected("utxo-public-method-name-conflict")
    }
}

#[k::function(partial)]
fn RegisteredUtxoIdentity(binding: k::Term<Binding>) -> k::Term<DeclarationId>;

k::equations! {
    for RegisteredUtxoIdentity;
    registered_utxo: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::Resource(owner)), _)) => owner;
}

#[k::function(partial, internal)]
pub fn CheckUtxoMembers(
    members: k::Term<UtxoMembers>, scope: k::Term<UtxoScope>,
    contents: k::Term<UtxoContents>,
) -> k::Term<UtxoContents>;

#[k::function(partial, internal)]
pub fn CheckOrderedUtxoMember(
    member: k::Term<UtxoMember>, scope: k::Term<UtxoScope>,
    contents: k::Term<UtxoContents>,
) -> k::Term<UtxoContents>;

k::equations! {
    for CheckUtxoMembers;
    next_member: (UtxoMemberList::More(head, rest), scope, contents) =>
        CheckUtxoMembers(rest, scope, CheckOrderedUtxoMember(head, scope, contents));
}

#[k::equation]
fn last_utxo_member(
    member: UtxoMember,
    scope: UtxoScope,
    contents: UtxoContents,
    k::term![CheckUtxoMembers(member, scope, contents)]: k::Term<UtxoContents>,
) -> k::Term<UtxoContents> {
    CheckOrderedUtxoMember(member, scope, contents)
}

k::equations! {
    for CheckOrderedUtxoMember;
    warn_in_prior_members: (member, scope, UtxoCheck::Reported(contents, warnings)) =>
        ExtendUtxoWarnings(CheckOrderedUtxoMember(member, scope, contents), warnings);
    refused_body_prefix: (_, _, UtxoCheck::BodyRejected(reason)) => UtxoCheck::BodyRejected(reason);
    refused_prefix: (_, _, UtxoCheck::Rejected(reason)) => UtxoCheck::Rejected(reason);
    unsupported_prefix: (_, _, UtxoCheck::Unsupported(reason)) => UtxoCheck::Unsupported(reason);
    storage: (Member::Storage(section), UtxoCheckScope::Context(_, _, outer), UtxoCheck::Collected(fields, bindings, parts)) =>
        AddUtxoFields(CheckFields(section, outer, FieldsCheck::Ready(fields, bindings)), parts);
    empty_storage: (Member::EmptyStorage(), _, contents @ UtxoCheck::Collected(_, _, _)) => contents;
    #[k::equation(owise)]
    callable: (member, UtxoCheckScope::Context(_, implemented, outer), UtxoCheck::Collected(fields, bindings, parts)) =>
        AddUtxoParts(CheckPart(member, map::update_all(outer, bindings), implemented), fields, bindings, parts);
}

#[k::equation]
fn check_private_utxo_member(
    function: AbiImplementation, owner: DeclarationId, outer: Map, fields: List, lexical: Map, parts: List,
    k::term![CheckOrderedUtxoMember(function, UtxoCheckScope::Context(owner, _, outer),
        UtxoCheck::Collected(fields, lexical, parts))]: k::Term<UtxoContents>,
) -> k::Term<UtxoContents> {
    CheckPrivateFunction(ReadResourceFunction(function, map::update_all(outer, lexical)),
        DeclId::UtxoHelper(owner, list::size(parts)), outer, UtxoCheck::Collected(fields, lexical, parts))
}

#[k::function(partial)]
fn CheckPrivateFunction(
    function: k::Term<ResourceFunction>, declaration: k::Term<DeclarationId>,
    outer: k::Term<Map<BindingName, Binding>>, contents: k::Term<UtxoContents>,
) -> k::Term<UtxoContents>;

#[k::function(partial)]
fn CheckPrivateFunctionBody(
    function: k::Term<ResourceFunction>, declaration: k::Term<DeclarationId>,
    outer: k::Term<Map<BindingName, Binding>>, contents: k::Term<UtxoContents>,
) -> k::Term<UtxoContents>;

#[k::function(partial)]
fn PublishPrivateFunction(
    declaration: k::Term<DeclarationId>, name: k::Term<string::String>, params: k::Term<List<TypedParameter>>,
    body: k::Term<CheckedBody>, contents: k::Term<UtxoContents>,
) -> k::Term<UtxoContents>;

k::equations! {
    for CheckPrivateFunction;
    scoped_private_signature: (MemberFunction::Function(name, parameters @ ParameterCheck::Ready(_, _), ResolvedAnnotation::Known(result), body), declaration,
        outer, UtxoCheck::Collected(fields, lexical, parts)) =>
        CheckPrivateFunctionBody(MemberFunction::Function(name, parameters, ResolvedAnnotation::Known(result), body), declaration, outer,
            UtxoCheck::Collected(fields, BindFunction(IdentifierText(name), Callee::Local(declaration), result, parameters, lexical), parts));
    rejected_private_signature: (MemberFunction::Function(_, ParameterCheck::Rejected(reason), _, _), _, _, _) =>
        UtxoCheck::Rejected(reason);
    unsupported_private_signature: (MemberFunction::Function(_, ParameterCheck::Unsupported(), _, _), _, _, _) =>
        UtxoCheck::Unsupported("parameter-type");
    rejected_private_result: (MemberFunction::Function(_, ParameterCheck::Ready(_, _), ResolvedAnnotation::Rejected(reason), _), _, _, _) =>
        UtxoCheck::Rejected(reason);
    unsupported_private_result: (MemberFunction::Function(_, ParameterCheck::Ready(_, _), ResolvedAnnotation::Unsupported(), _), _, _, _) =>
        UtxoCheck::Unsupported("result-type");
}

k::equations! {
    for CheckPrivateFunctionBody;
    checked_private_body: (MemberFunction::Function(name, ParameterCheck::Ready(params, arguments), ResolvedAnnotation::Known(result), body), declaration,
        outer, UtxoCheck::Collected(fields, lexical, parts)) =>
        PublishPrivateReport(declaration, IdentifierText(name), params,
            CheckBracedBodyReportIn(body, result, map::update_all(map::update_all(outer, lexical), arguments), Mode::Method()),
            UtxoCheck::Collected(fields, lexical, parts));
}

k::equations! {
    for PublishPrivateFunction;
    private_body_ready: (declaration, name, params, BodyCheck::Ready(result, body), UtxoCheck::Collected(fields, lexical, parts)) =>
        UtxoCheck::Collected(fields, lexical, list::concat(parts,
            list::item(UtxoPart::PrivateMethod(declaration, ResourceMethod::Method(name, params, result, body)))));
    rejected_private_body: (_, _, _, BodyCheck::Rejected(reason), _) => UtxoCheck::Rejected(crate::types::ProblemReason(reason));
    unsupported_private_body: (_, _, _, BodyCheck::Unsupported(reason), _) => UtxoCheck::Unsupported(reason);
}

#[k::function(total, internal)]
pub fn AddUtxoFields(fields: k::Term<CheckedFields>, parts: k::Term<List<TypedUtxoPart>>) -> k::Term<UtxoContents>;

k::equations! {
    for AddUtxoFields;
    fields_checked: (FieldsCheck::Ready(fields, lexical), parts) => UtxoCheck::Collected(fields, lexical, parts);
    rejected_storage: (FieldsCheck::Rejected(reason), _) => UtxoCheck::Rejected(reason);
    unsupported_storage: (FieldsCheck::Unsupported(), _) => UtxoCheck::Unsupported("storage-field-type");
}

#[k::function(total, internal)]
pub fn AddUtxoParts(
    next: k::Term<CheckedParts>, fields: k::Term<List<TypedStorageField>>,
    lexical: k::Term<Map<BindingName, Binding>>, parts: k::Term<List<TypedUtxoPart>>,
) -> k::Term<UtxoContents>;

k::equations! {
    for AddUtxoParts;
    part_report: (PartsCheck::Reported(next, warnings), fields, lexical, parts) =>
        UtxoCheck::Reported(AddUtxoParts(next, fields, lexical, parts), warnings);
    part_checked: (PartsCheck::Ready(next), fields, lexical, parts) =>
        UtxoCheck::Collected(fields, lexical, list::concat(parts, next));
    rejected_member_body: (PartsCheck::BodyRejected(reason), _, _, _) => UtxoCheck::BodyRejected(reason);
    rejected_member: (PartsCheck::Rejected(reason), _, _, _) => UtxoCheck::Rejected(reason);
    unsupported_member: (PartsCheck::Unsupported(reason), _, _, _) => UtxoCheck::Unsupported(reason);
}

#[k::function(total, internal)]
pub fn PublishUtxo(name: k::Term<string::String>, contents: k::Term<UtxoContents>) -> k::Term<DefinitionResult>;

k::equations! {
    for PublishUtxo;
    reported_utxo: (name, UtxoCheck::Reported(contents, warnings)) =>
        DeclarationCheck::Reported(PublishUtxo(name, contents), WarningGroup::Utxo(name, warnings));
    checked_utxo: (name, UtxoCheck::Collected(fields, _, parts)) =>
        DeclarationCheck::Ready(Definition::Utxo(name, fields, parts));
    rejected_utxo_body: (_, UtxoCheck::BodyRejected(reason)) => DeclarationCheck::BodyRejected(reason);
    rejected_utxo: (_, UtxoCheck::Rejected(reason)) => DeclarationCheck::Rejected(reason);
    unsupported_utxo: (_, UtxoCheck::Unsupported(reason)) => DeclarationCheck::Unsupported(reason);
}

#[k::function(partial, internal)]
pub fn CheckPart(
    member: k::Term<UtxoMember>,
    bindings: k::Term<Map<BindingName, Binding>>,
    implemented: k::Term<Set<DeclarationId>>,
) -> k::Term<CheckedParts>;

k::equations! {
    for CheckPart;
    constructor: (Member::Constructor(_, function), storage, implemented) =>
        CheckConstructor(ReadResourceFunction(function, storage), HasWrittenResourceResult(function), storage, implemented);
    unit_method: (Member::UnitMethod(name, body), storage, _) =>
        PublishPublicMethod(CheckResourceMethod(name, body, AggregateType::Unit(), storage));
    value_method: (Member::Method(name, ty, body), storage, _) =>
        PublishPublicMethod(CheckResourceMethod(name, body, Annotated(ty), storage));
    parameterized_unit_method: (Member::UnitMethodWithParameters(name, params, body), bindings, _) =>
        PublishPublicMethod(CheckParameterizedMethod(name, body, AggregateType::Unit(),
            CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), bindings));
    parameterized_value_method: (Member::MethodWithParameters(name, params, ty, body), bindings, _) =>
        PublishPublicMethod(CheckParameterizedMethod(name, body, Annotated(ty),
            CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), bindings));
    abi_implementation: (member @ Member::AbiImpl(abi, _), storage, _) =>
        CheckAbiImplementation(abi, FindBinding(storage, Qualified::Abi(IdentifierText(abi))), member, storage);
    empty_abi_implementation: (member @ Member::AbiImplEmpty(abi), storage, _) =>
        CheckAbiImplementation(abi, FindBinding(storage, Qualified::Abi(IdentifierText(abi))), member, storage);
}

#[k::function(partial, internal)]
pub fn CheckResourceMethod(
    name: k::Term<SourceIdentifier>,
    body: k::Term<BracedBlock>,
    result: k::Term<ValueType>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<CheckedMethods>;

#[k::function(partial, internal)]
pub fn CheckParameterizedMethod(
    name: k::Term<SourceIdentifier>,
    body: k::Term<BracedBlock>,
    result: k::Term<ValueType>,
    parameters: k::Term<CheckedParameters>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<CheckedMethods>;

#[k::function(total, internal)]
pub fn PublishMethod(
    name: k::Term<SourceIdentifier>,
    parameters: k::Term<List<TypedParameter>>,
    body: k::Term<CheckedBody>,
) -> k::Term<CheckedMethods>;

#[k::function(partial, internal)]
pub fn PublishPublicMethod(method: k::Term<CheckedMethods>) -> k::Term<CheckedParts>;

k::equations! {
    for CheckResourceMethod;
    method_body: (name, body, result, bindings) =>
        PublishMethodReport(name, [], CheckBracedBodyReportIn(body, result, bindings, Mode::Method()));
}

k::equations! {
    for CheckParameterizedMethod;
    ready_parameters: (name, body, result, ParameterCheck::Ready(params, arguments), bindings) =>
        PublishMethodReport(name, params, CheckBracedBodyReportIn(body, result, map::update_all(bindings, arguments), Mode::Method()));
    rejected_parameters: (_, _, _, ParameterCheck::Rejected(reason), _) => MethodsCheck::Rejected(reason);
    unsupported_parameters: (_, _, _, ParameterCheck::Unsupported(), _) => MethodsCheck::Unsupported("parameter-type");
}

k::equations! {
    for PublishMethod;
    checked_method: (name, params, BodyCheck::Ready(result, body)) =>
        MethodsCheck::Ready(list::item(ResourceMethod::Method(IdentifierText(name), params, result, body)),
            list::item(IdentifierOrigin(name)));
    rejected_method: (_, _, BodyCheck::Rejected(reason)) => MethodsCheck::BodyRejected(reason);
    unsupported_method: (_, _, BodyCheck::Unsupported(reason)) => MethodsCheck::Unsupported(reason);
}

k::equations! {
    for PublishPublicMethod;
    reported_public_method: (MethodsCheck::Reported(result, warnings)) =>
        PartsCheck::Reported(PublishPublicMethod(result), warnings);
    public_method: (MethodsCheck::Ready(methods, _)) =>
        PartsCheck::Ready(list::item(UtxoPart::PublicMethod(list::get(methods, 0))));
    rejected_public_method_body: (MethodsCheck::BodyRejected(reason)) => PartsCheck::BodyRejected(reason);
    rejected_public_method: (MethodsCheck::Rejected(reason)) => PartsCheck::Rejected(reason);
    unsupported_public_method: (MethodsCheck::Unsupported(reason)) => PartsCheck::Unsupported(reason);
}

#[k::function(partial, internal)]
pub fn CheckAbiImplementation(
    abi: k::Term<SourceIdentifier>,
    declared: k::Term<Binding>,
    member: k::Term<UtxoMember>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<CheckedParts>;

k::equations! {
    for CheckAbiImplementation;
    compare_checked_methods: (name, BoundName::Bound(BindingPlace::AbiDeclaration(declared), Expected::Fixed(AggregateType::Abi(abi)), _), Member::AbiImpl(_, methods), bindings) =>
        PublishAbiImplementation(name, abi, declared, CheckAbiMethods(methods, bindings));
    compare_empty_implementation: (name, BoundName::Bound(BindingPlace::AbiDeclaration(declared), Expected::Fixed(AggregateType::Abi(abi)), _), Member::AbiImplEmpty(_), _) =>
        PublishAbiImplementation(name, abi, declared, MethodsCheck::Ready([], []));
    #[k::equation(owise)]
    missing_abi_declaration: (_, _, _, _) => PartsCheck::Rejected("unknown-abi");
}

#[k::function(partial, internal)]
pub fn PublishAbiImplementation(
    name: k::Term<SourceIdentifier>,
    abi: k::Term<DeclarationId>,
    declared: k::Term<List<TypedAbiMethod>>,
    methods: k::Term<CheckedMethods>,
) -> k::Term<CheckedParts>;

#[k::function(partial, internal)]
pub fn VerifyAbiMethods(
    abi: k::Term<DeclarationId>,
    implementation_origin: k::Term<SourceOrigin>,
    method_order: k::Term<List<string::String>>,
    methods: k::Term<List<TypedResourceMethod>>,
    origins: k::Term<List<SourceOrigin>>,
    index: k::Term<Int>,
    remaining: k::Term<Map<string::String, TypedAbiMethod>>,
) -> k::Term<CheckedParts>;

#[k::function(partial, internal)]
pub fn VerifyNextAbiMethod(
    abi: k::Term<DeclarationId>,
    implementation_origin: k::Term<SourceOrigin>,
    method_order: k::Term<List<string::String>>,
    methods: k::Term<List<TypedResourceMethod>>,
    origins: k::Term<List<SourceOrigin>>,
    index: k::Term<Int>,
    remaining: k::Term<Map<string::String, TypedAbiMethod>>,
    method: k::Term<TypedResourceMethod>,
) -> k::Term<CheckedParts>;

#[k::function(total, internal)]
pub fn VerifyAbiMethodSignature(
    abi: k::Term<DeclarationId>,
    origin: k::Term<SourceOrigin>,
    method: k::Term<TypedResourceMethod>,
    signature: k::Term<TypedAbiMethod>,
    next: k::Term<CheckedParts>,
) -> k::Term<CheckedParts>;

#[k::function(partial, internal)]
pub fn CheckAbiMethods(
    methods: k::Term<AbiImplementations>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<CheckedMethods>;

#[k::function(partial, internal)]
pub fn CheckAbiMethod(
    method: k::Term<AbiImplementation>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<CheckedMethods> {
    CheckResolvedAbiMethod(ReadResourceFunction(method, bindings), bindings)
}

#[k::function(partial)]
fn CheckResolvedAbiMethod(method: k::Term<ResourceFunction>, bindings: k::Term<Map<BindingName, Binding>>) -> k::Term<CheckedMethods>;

#[k::function(total, internal)]
pub fn JoinMethods(
    first: k::Term<CheckedMethods>,
    rest: k::Term<CheckedMethods>,
) -> k::Term<CheckedMethods>;

k::equations! {
    for PublishAbiImplementation;
    reported_implementation: (name, abi, declared, MethodsCheck::Reported(result, warnings)) =>
        PartsCheck::Reported(PublishAbiImplementation(name, abi, declared, result),
            list::item(MemberWarning::AbiMethods(IdentifierText(name), warnings)));
    implementation: (name, abi, declared, MethodsCheck::Ready(methods, origins)) =>
        VerifyAbiMethods(abi, IdentifierOrigin(name), AbiMethodNames(declared, 0),
            methods, origins, 0, AbiMethodTable(declared, 0, map::empty()));
    rejected_implementation_body: (_, _, _, MethodsCheck::BodyRejected(reason)) => PartsCheck::BodyRejected(reason);
    rejected_implementation: (_, _, _, MethodsCheck::Rejected(reason)) => PartsCheck::Rejected(reason);
    unsupported_implementation: (_, _, _, MethodsCheck::Unsupported(reason)) => PartsCheck::Unsupported(reason);
}

k::equations! {
    for VerifyAbiMethods;
    #[k::requires(index < list::size(methods))]
    next_method: (abi, implementation_origin, method_order, methods, origins, index, remaining) =>
        VerifyNextAbiMethod(abi, implementation_origin, method_order, methods, origins, index, remaining, list::get(methods, index));
    #[k::requires(index == list::size(methods) && map::size(remaining) == 0)]
    all_methods: (abi, _, method_order, methods, _, index, remaining) =>
        PartsCheck::Ready(list::item(UtxoPart::AbiImplementation(abi, methods, method_order)));
    #[k::requires(index == list::size(methods) && map::size(remaining) > 0)]
    missing_method: (_, origin, _, methods, _, index, remaining) =>
        PartsCheck::BodyRejected(AttributeProblem("abi-method-not-found", origin));
}

k::equations! {
    for VerifyNextAbiMethod;
    #[k::requires(map::in_keys(name, remaining))]
    known_abi_method: (abi, implementation_origin, method_order, methods, origins, index, remaining, method @ ResourceMethod::Method(name, _, _, _)) =>
        VerifyAbiMethodSignature(abi, list::get(origins, index), method, map::get(remaining, name),
            VerifyAbiMethods(abi, implementation_origin, method_order, methods, origins, index + 1, map::remove(remaining, name)));
    #[k::requires(!map::in_keys(name, remaining))]
    unexpected_abi_method: (_, _, _, _, origins, index, remaining, ResourceMethod::Method(name, _, _, _)) =>
        PartsCheck::BodyRejected(AttributeProblem("abi-method-not-found", list::get(origins, index)));
}

k::equations! {
    for VerifyAbiMethodSignature;
    #[k::requires(list::size(implemented) != list::size(declared))]
    parameter_count: (abi, origin, ResourceMethod::Method(_, implemented, _, _), AbiMethod::Method(name, declared, _), _) =>
        PartsCheck::BodyRejected(AbiMethodArityProblem(abi, name, list::size(declared), list::size(implemented), origin));
    #[k::requires(list::size(implemented) == list::size(declared) && !kequal::eq(StructuralTypes(ParameterTypes(implemented, 0)), StructuralTypes(ParameterTypes(declared, 0))))]
    parameter_types: (_, _, ResourceMethod::Method(_, implemented, _, _), AbiMethod::Method(_, declared, _), _) =>
        PartsCheck::BodyRejected("call-argument-type");
    #[k::requires(list::size(implemented) == list::size(declared) && kequal::eq(StructuralTypes(ParameterTypes(implemented, 0)), StructuralTypes(ParameterTypes(declared, 0))) && !kequal::eq(StructuralType(crate::invoke::AbiMethodResult(found)), StructuralType(crate::invoke::AbiMethodResult(expected))))]
    result_type: (abi, origin, ResourceMethod::Method(_, implemented, found, _), AbiMethod::Method(name, declared, expected), _) =>
        PartsCheck::BodyRejected(AbiMethodReturnProblem(abi, name, origin));
    #[k::equation(owise)]
    compatible_signature: (_, _, ResourceMethod::Method(_, _, _, _), AbiMethod::Method(_, _, _), next) => next;
}

#[k::function(total)]
fn AbiMethodArityProblem(
    abi: k::Term<DeclarationId>, method: k::Term<string::String>, expected: k::Term<Int>, found: k::Term<Int>,
    origin: k::Term<SourceOrigin>,
) -> k::Term<CheckProblem>;

k::equations! {
    for AbiMethodArityProblem;
    unlocated_arity_problem: (_, _, _, _, Origin::Unlocated()) => "call-argument-count";
    located_arity_problem: (abi, method, expected, found, origin @ Origin::Span(_, _, _)) =>
        AttributeProblem(Problem::AbiMethodArity(abi, method, expected, found), origin);
}

#[k::function(total)]
fn AbiMethodReturnProblem(
    abi: k::Term<DeclarationId>, method: k::Term<string::String>, origin: k::Term<SourceOrigin>,
) -> k::Term<CheckProblem>;

k::equations! {
    for AbiMethodReturnProblem;
    unlocated_return_problem: (_, _, Origin::Unlocated()) => "return-mismatch";
    located_return_problem: (abi, method, Origin::Span(_, _, _)) => Problem::AbiMethodReturn(abi, method);
}

k::equations! {
    for CheckAbiMethods;
    more_methods: (ImplementationList::More(head, rest), bindings) =>
        JoinMethods(CheckAbiMethod(head, bindings), CheckAbiMethods(rest, bindings));
}

#[k::equation]
fn last_abi_method(
    method: AbiImplementation,
    bindings: Map,
    k::term![CheckAbiMethods(method, bindings)]: k::Term<CheckedMethods>,
) -> k::Term<CheckedMethods> {
    CheckAbiMethod(method, bindings)
}

k::equations! {
    for CheckResolvedAbiMethod;
    ready_implementation: (MemberFunction::Function(name, parameters @ ParameterCheck::Ready(_, _), ResolvedAnnotation::Known(result), body), bindings) =>
        CheckParameterizedMethod(name, body, result, parameters, bindings);
    rejected_implementation_parameters: (MemberFunction::Function(_, ParameterCheck::Rejected(reason), _, _), _) =>
        MethodsCheck::BodyRejected(reason);
    unsupported_implementation_parameters: (MemberFunction::Function(_, ParameterCheck::Unsupported(), _, _), _) =>
        MethodsCheck::Unsupported("parameter-type");
    rejected_result: (MemberFunction::Function(_, ParameterCheck::Ready(_, _), ResolvedAnnotation::Rejected(reason), _), _) =>
        MethodsCheck::BodyRejected(reason);
    unsupported_result: (MemberFunction::Function(_, ParameterCheck::Ready(_, _), ResolvedAnnotation::Unsupported(), _), _) =>
        MethodsCheck::Unsupported("result-type");
}

k::equations! {
    for JoinMethods;
    join_first_warnings: (MethodsCheck::Reported(first, warnings), rest) =>
        PrependMethodWarnings(JoinMethods(first, rest), warnings);
    join_later_warnings: (first @ MethodsCheck::Ready(_, _), MethodsCheck::Reported(rest, warnings)) =>
        PrependMethodWarnings(JoinMethods(first, rest), warnings);
    join_methods_joined: (MethodsCheck::Ready(first, first_origins), MethodsCheck::Ready(rest, rest_origins)) =>
        MethodsCheck::Ready(list::concat(first, rest), list::concat(first_origins, rest_origins));
    join_methods_first_body_rejected: (MethodsCheck::BodyRejected(reason), _) => MethodsCheck::BodyRejected(reason);
    join_methods_first_rejected: (MethodsCheck::Rejected(reason), _) => MethodsCheck::Rejected(reason);
    join_methods_first_unsupported: (MethodsCheck::Unsupported(reason), _) => MethodsCheck::Unsupported(reason);
    join_methods_later_body_rejected: (MethodsCheck::Ready(_, _), MethodsCheck::BodyRejected(reason)) => MethodsCheck::BodyRejected(reason);
    join_methods_later_rejected: (MethodsCheck::Ready(_, _), MethodsCheck::Rejected(reason)) => MethodsCheck::Rejected(reason);
    join_methods_later_unsupported: (MethodsCheck::Ready(_, _), MethodsCheck::Unsupported(reason)) => MethodsCheck::Unsupported(reason);
}

#[k::function(partial, internal)]
pub fn CheckConstructor(
    function: k::Term<ResourceFunction>,
    written_result: k::Term<Bool>,
    storage: k::Term<Map<BindingName, Binding>>,
    implemented: k::Term<Set<DeclarationId>>,
) -> k::Term<CheckedParts>;

#[k::function(total, internal)]
pub fn PublishConstructor(
    name: k::Term<string::String>,
    parameters: k::Term<List<TypedParameter>>,
    body: k::Term<CheckedBody>,
) -> k::Term<CheckedParts>;

k::equations! {
    for CheckConstructor;
    check_body: (MemberFunction::Function(name, ParameterCheck::Ready(params, arguments), ResolvedAnnotation::Known(_), body),
        false, storage, implemented) =>
        PublishConstructorReport(IdentifierText(name), params, CheckBracedBodyReportIn(body, AggregateType::Unit(),
            map::update_all(storage, arguments), Mode::Constructor(implemented)));
    #[k::requires(FormalAnnotationsResolved(parameters))]
    written_result: (MemberFunction::Function(_, parameters, ResolvedAnnotation::Known(_), _), true, _, _) =>
        PartsCheck::Rejected("constructor-explicit-result");
    #[k::requires(FormalAnnotationsResolved(parameters))]
    rejected_constructor_result: (MemberFunction::Function(_, parameters, ResolvedAnnotation::Rejected(reason), _), _, _, _) =>
        PartsCheck::Rejected(reason);
    unsupported_constructor_result: (MemberFunction::Function(_, ParameterCheck::Ready(_, _), ResolvedAnnotation::Unsupported(), _), _, _, _) =>
        PartsCheck::Unsupported("constructor-result-type");
    #[k::equation(owise)]
    rejected_parameter: (MemberFunction::Function(_, ParameterCheck::Rejected(reason), _, _), _, _, _) =>
        PartsCheck::Rejected(reason);
    unsupported_parameter: (MemberFunction::Function(_, ParameterCheck::Unsupported(), _, _), _, _, _) =>
        PartsCheck::Unsupported("parameter-type");
}

k::equations! {
    for PublishConstructor;
    publish_constructor_constructor: (name, params, BodyCheck::Ready(_, body)) =>
        PartsCheck::Ready(list::item(UtxoPart::Constructor(name, params, body)));
    rejected_body: (_, _, BodyCheck::Rejected(reason)) => PartsCheck::BodyRejected(reason);
    unsupported_body: (_, _, BodyCheck::Unsupported(reason)) => PartsCheck::Unsupported(reason);
}

#[k::function(partial, internal)]
pub fn PlanYield(
    names: k::Term<YieldAbis>,
    bindings: k::Term<Map<BindingName, Binding>>,
    implemented: k::Term<Set<DeclarationId>>,
    next: k::Term<Plan>,
) -> k::Term<Plan>;

#[k::function(partial)]
fn PrependYieldAbi(binding: k::Term<Binding>, implemented: k::Term<Set<DeclarationId>>, tail: k::Term<Plan>) -> k::Term<Plan>;

k::equations! {
    for PlanYield;
    trailing_yielded_abi: (YieldAbiList::TrailingAbi(name), bindings, implemented, next) =>
        PlanYield(name, bindings, implemented, next);
    prepend_yield_operand: (YieldAbiList::More(name, rest), bindings, implemented, next) =>
        PrependYieldAbi(FindBinding(bindings, Qualified::Abi(IdentifierText(name))), implemented,
            PlanYield(rest, bindings, implemented, next));
}

#[k::equation]
fn last_yielded_abi(
    name: SourceIdentifier, bindings: Map, implemented: Set, next: Plan,
    k::term![PlanYield(name, bindings, implemented, next)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PrependYieldAbi(FindBinding(bindings, Qualified::Abi(IdentifierText(name))), implemented, Pending::Yield([], next))
}

k::equations! {
    for PrependYieldAbi;
    #[k::requires(set::contains(abi, implemented))]
    implemented_yield_operand: (BoundName::Bound(BindingPlace::AbiDeclaration(_), Expected::Fixed(AggregateType::Abi(abi)), _),
        implemented, Pending::Yield(rest, next)) => Pending::Yield(list::concat(list::item(abi), rest), next);
    #[k::equation(owise)]
    unavailable_yield_operand: (_, _, _) => Pending::Error("unavailable-yield-abi");
}

#[k::function(total, internal)]
pub fn PublishConstructorReport(
    name: k::Term<string::String>, parameters: k::Term<List<TypedParameter>>, report: k::Term<CheckedBodyReport>,
) -> k::Term<CheckedParts>;

k::equations! {
    for PublishConstructorReport;
    clean_constructor: (name, params, BodyReport::Checked(body, [])) => PublishConstructor(name, params, body);
    warned_constructor: (name, params, BodyReport::Checked(body, [first, rest @ ..])) =>
        PartsCheck::Reported(PublishConstructor(name, params, body),
            list::item(MemberWarning::Constructor(name, list::concat(list::item(first), rest))));
}

#[k::function(total, internal)]
pub fn ExtendUtxoWarnings(contents: k::Term<UtxoContents>, earlier: k::Term<List<MemberWarnings>>) -> k::Term<UtxoContents>;

k::equations! {
    for ExtendUtxoWarnings;
    later_warnings: (UtxoCheck::Reported(contents, newer), earlier) =>
        UtxoCheck::Reported(contents, list::concat(earlier, newer));
    #[k::equation(owise)]
    first_warnings: (contents, earlier) => UtxoCheck::Reported(contents, earlier);
}

#[k::function(partial)]
fn PublishPrivateReport(
    declaration: k::Term<DeclarationId>, name: k::Term<string::String>, params: k::Term<List<TypedParameter>>,
    report: k::Term<CheckedBodyReport>, contents: k::Term<UtxoContents>,
) -> k::Term<UtxoContents>;

k::equations! {
    for PublishPrivateReport;
    clean_private_method: (declaration, name, params, BodyReport::Checked(body, []), contents) =>
        PublishPrivateFunction(declaration, name, params, body, contents);
    reported_private_method: (declaration, name, params, BodyReport::Checked(body, [first, rest @ ..]), contents) =>
        UtxoCheck::Reported(PublishPrivateFunction(declaration, name, params, body, contents),
            list::item(MemberWarning::PrivateMethod(declaration, name, list::concat(list::item(first), rest))));
}

#[k::function(total)]
fn PublishMethodReport(
    name: k::Term<SourceIdentifier>, params: k::Term<List<TypedParameter>>, report: k::Term<CheckedBodyReport>,
) -> k::Term<CheckedMethods>;

k::equations! {
    for PublishMethodReport;
    clean_method: (name, params, BodyReport::Checked(body, [])) => PublishMethod(name, params, body);
    reported_method: (name, params, BodyReport::Checked(body, [first, rest @ ..])) =>
        MethodsCheck::Reported(PublishMethod(name, params, body),
            list::item(MemberWarning::Method(IdentifierText(name), list::concat(list::item(first), rest))));
}

#[k::function(total)]
fn PrependMethodWarnings(
    result: k::Term<CheckedMethods>, earlier: k::Term<List<MemberWarnings>>,
) -> k::Term<CheckedMethods>;

k::equations! {
    for PrependMethodWarnings;
    sequential_warnings: (MethodsCheck::Reported(result, later), earlier) =>
        MethodsCheck::Reported(result, list::concat(earlier, later));
    #[k::equation(owise)]
    first_method_warnings: (result, earlier) => MethodsCheck::Reported(result, earlier);
}
