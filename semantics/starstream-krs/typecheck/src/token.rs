//! Check token declarations, member signatures, and storage-scoped bodies.

use crate::annotations::{AnnotationResolution, ResolvedAnnotation, ScopedAnnotation};
use crate::artifact::{
    BodyCheck, BodyReport, CheckBracedBodyReportIn, CheckedBody, CheckedBodyReport,
};
use crate::calls::BindFunction;
use crate::declaration::{
    DeclarationCheck, DefinitionResult, MemberWarning, MemberWarnings, WarningGroup,
};
use crate::invoke::FindBinding;
use crate::names::IdentifierText;
use crate::parameters::{ParameterCheck, ParameterTypes};
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Mode, Qualified};
use crate::resource_scope::{
    HasWrittenResourceResult, MemberFunction, ReadResourceFunction, ResourceFunction,
    ResourceMemberId,
};
use crate::types::Expected;
use crate::validate::SupportsStoredValue;
use k::builtin::{Bool, Int, List, Map, Set, kequal, list, map, set, string};
use starstream_syntax::abi::{AbiImplementation, AbiImplementations, ImplementationList};
use starstream_syntax::token::{
    Field as SourceField, Fields, Part, Parts, TokenField, TokenFields, TokenPart, TokenParts,
};
use starstream_syntax::{SourceIdentifier, TypeAnnotation};
use starstream_typed_ast::call::{Callee, DeclId, DeclKind, DeclarationId};
use starstream_typed_ast::token::{
    Field, Kind, Member, TokenMemberKind, TypedTokenField, TypedTokenMember,
};
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{Definition, ResultType, TypedParameter};

k::sorts! { TokenShape; TokenContents; }

#[k::constructors(sort = TokenShape, result = k::KResult, internal)]
pub enum Shape {
    #[k::syntax("#tokenShape({has_mint}, {token_impls}, {annotated_mint})")]
    Summary {
        has_mint: Bool,
        token_impls: Int,
        annotated_mint: Bool,
    },
}

#[k::function(partial, internal)]
pub fn CheckTokenDeclaration(
    name: k::Term<SourceIdentifier>,
    parts: k::Term<TokenParts>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<DefinitionResult> {
    CheckTokenShape(
        TokenShapeOf(parts, Shape::Summary(false, 0, false)),
        IdentifierText(name),
        parts,
        scope,
    )
}

#[k::function(partial, internal)]
pub fn TokenShapeOf(parts: k::Term<TokenParts>, shape: k::Term<TokenShape>) -> k::Term<TokenShape>;

k::equations! {
    for TokenShapeOf;
    more_token_parts: (Parts::MoreParts(part, rest), shape) => TokenShapeOf(rest, AddTokenPart(part, shape));
}

#[k::equation]
fn last_token_part(
    part: TokenPart,
    shape: TokenShape,
    k::term![TokenShapeOf(part, shape)]: k::Term<TokenShape>,
) -> k::Term<TokenShape> {
    AddTokenPart(part, shape)
}

#[k::function(total, internal)]
pub fn AddTokenPart(part: k::Term<TokenPart>, shape: k::Term<TokenShape>) -> k::Term<TokenShape>;

k::equations! {
    for AddTokenPart;
    count_mint: (Part::Mint(_, function), Shape::Summary(_, token_impls, annotated)) =>
        Shape::Summary(true, token_impls, annotated || HasWrittenResourceResult(function));
    #[k::requires(string::eq(IdentifierText(abi), "Token"))]
    count_token_impl: (Part::TokenAbiImpl(abi, _), Shape::Summary(has_mint, token_impls, annotated)) =>
        Shape::Summary(has_mint, token_impls + 1, annotated);
    #[k::requires(string::eq(IdentifierText(abi), "Token"))]
    count_empty_token_impl: (Part::TokenAbiImplEmpty(abi), Shape::Summary(has_mint, token_impls, annotated)) =>
        Shape::Summary(has_mint, token_impls + 1, annotated);
    #[k::equation(owise)]
    other_token_part: (_, shape) => shape;
}

#[k::function(partial, internal)]
pub fn CheckTokenShape(
    shape: k::Term<TokenShape>,
    name: k::Term<string::String>,
    parts: k::Term<TokenParts>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for CheckTokenShape;
    // The native checker resolves structural errors before it checks member bodies.
    missing_mint: (Shape::Summary(false, _, _), _, _, _) => DeclarationCheck::Rejected("token-missing-mint");
    missing_token_impl: (Shape::Summary(true, 0, _), _, _, _) => DeclarationCheck::Rejected("token-missing-impl");
    #[k::requires(token_impls > 1)]
    duplicate_token_impl: (Shape::Summary(true, token_impls, _), _, _, _) => DeclarationCheck::Rejected("token-duplicate-impl");
    explicit_mint_result: (Shape::Summary(true, 1, true), _, _, _) => DeclarationCheck::Rejected("mint-explicit-result");
    valid_token_shape: (Shape::Summary(true, 1, false), name, parts, scope) =>
        PublishToken(name, CheckTokenParts(parts, TokenBodyOwner(FindBinding(scope, Qualified::Type(name))),
            scope, Contents::Collected([], [], map::empty())));
}

#[k::function(partial)]
fn TokenBodyOwner(binding: k::Term<Binding>) -> k::Term<DeclarationId>;

k::equations! {
    for TokenBodyOwner;
    declared_token_body_owner: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::ConcreteToken(owner)), _)) => owner;
}

#[k::constructors(sort = TokenContents, result = k::KResult, internal)]
pub enum Contents {
    #[k::syntax("#reportedToken({result}, {warnings})")]
    Reported {
        result: TokenContents,
        warnings: List<MemberWarnings>,
    },
    #[k::syntax("#collectedToken({fields}, {members}, {lexical})")]
    Collected {
        fields: List<TypedTokenField>,
        members: List<TypedTokenMember>,
        lexical: Map<BindingName, Binding>,
    },
    #[k::syntax("#rejectedToken({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#rejectedTokenBody({problem})")]
    BodyRejected { problem: crate::types::CheckProblem },
    #[k::syntax("#unsupportedToken({reason})")]
    Unsupported { reason: string::String },
}

#[k::function(partial, internal)]
pub fn TokenCallables(
    parts: k::Term<TokenParts>,
    owner: k::Term<DeclarationId>,
    scope: k::Term<Map<BindingName, Binding>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial, internal)]
pub fn BindTokenPart(
    part: k::Term<TokenPart>,
    owner: k::Term<DeclarationId>,
    scope: k::Term<Map<BindingName, Binding>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for TokenCallables;
    token_callable_parts: (Parts::MoreParts(head, rest), owner, scope, nominal) =>
        TokenCallables(rest, owner, scope, BindTokenPart(head, owner, scope, nominal));
}

#[k::equation]
fn last_token_callable(
    part: TokenPart,
    owner: DeclarationId,
    scope: Map,
    nominal: Map,
    k::term![TokenCallables(part, owner, scope, nominal)]: k::Term<Map>,
) -> k::Term<Map> {
    BindTokenPart(part, owner, scope, nominal)
}

k::equations! {
    for BindTokenPart;
    register_burn: (Part::Burn(_, function), owner, scope, nominal) =>
        BindBurn(ReadResourceFunction(function, map::update_all(scope, nominal)), owner, nominal);
    #[k::equation(owise)]
    token_part_does_not_export: (_, _, _, nominal) => nominal;
}

#[k::function(partial, internal)]
pub fn BindBurn(
    member: k::Term<ResourceFunction>,
    owner: k::Term<DeclarationId>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for BindBurn;
    burn_signature: (MemberFunction::Function(name, params, ResolvedAnnotation::Known(result), _), owner, scope) =>
        BindFunction(Qualified::Method(owner, IdentifierText(name)), Callee::TokenBurn(ResourceMemberId(owner, DeclKind::TokenBurn(), name)), result, params, scope);
    #[k::equation(owise)]
    unresolved_burn_result: (_, _, scope) => scope;
}

#[k::function(partial, internal)]
pub fn CheckTokenParts(
    parts: k::Term<TokenParts>,
    owner: k::Term<DeclarationId>,
    scope: k::Term<Map<BindingName, Binding>>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

#[k::function(partial, internal)]
pub fn CheckTokenPart(
    part: k::Term<TokenPart>,
    owner: k::Term<DeclarationId>,
    scope: k::Term<Map<BindingName, Binding>>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for CheckTokenParts;
    token_parts_in_source_order: (Parts::MoreParts(head, rest), owner, scope, contents) =>
        CheckTokenParts(rest, owner, scope, CheckTokenPart(head, owner, scope, contents));
}

#[k::equation]
fn last_checked_token_part(
    part: TokenPart,
    owner: DeclarationId,
    scope: Map,
    contents: TokenContents,
    k::term![CheckTokenParts(part, owner, scope, contents)]: k::Term<TokenContents>,
) -> k::Term<TokenContents> {
    CheckTokenPart(part, owner, scope, contents)
}

k::equations! {
    for CheckTokenPart;
    previous_token_warnings: (part, owner, scope, Contents::Reported(contents, warnings)) =>
        PrependTokenWarnings(CheckTokenPart(part, owner, scope, contents), warnings);
    rejected_token_prefix: (_, _, _, Contents::Rejected(reason)) => Contents::Rejected(reason);
    rejected_token_body_prefix: (_, _, _, Contents::BodyRejected(problem)) => Contents::BodyRejected(problem);
    unsupported_token_prefix: (_, _, _, Contents::Unsupported(reason)) => Contents::Unsupported(reason);
    token_storage: (Part::TokenStorage(fields), _, scope, contents @ Contents::Collected(_, _, _)) => CheckTokenFields(fields, scope, contents);
    empty_token_storage: (Part::EmptyTokenStorage(), _, _, contents @ Contents::Collected(_, _, _)) => contents;
    mint_body: (Part::Mint(_, function), owner, scope, contents @ Contents::Collected(_, _, _)) =>
        CheckTokenFunction(Kind::Mint(), ReadResourceFunction(function, scope), scope, owner, 0, contents);
    burn_body: (Part::Burn(_, function), owner, scope, contents @ Contents::Collected(_, _, _)) =>
        CheckTokenFunction(Kind::Burn(), ReadResourceFunction(function, scope), scope, owner, 0, contents);
    #[k::requires(string::eq(IdentifierText(abi), "Token"))]
    token_callbacks: (Part::TokenAbiImpl(abi, methods), owner, scope, contents @ Contents::Collected(_, _, _)) =>
        CheckTokenCallbacks(methods, scope, owner, contents);
    #[k::requires(string::eq(IdentifierText(abi), "Token"))]
    empty_token_callbacks: (Part::TokenAbiImplEmpty(abi), _, _, Contents::Collected(_, _, _)) => Contents::Rejected("abi-method-not-found");
    #[k::equation(owise)]
    unsupported_token_abi: (_, _, _, _) => Contents::Unsupported("token-abi");
}

#[k::equation]
fn check_token_helper(
    function: AbiImplementation,
    owner: DeclarationId,
    scope: Map,
    contents: TokenContents,
    k::term![CheckTokenPart(function, owner, scope, contents @ Contents::Collected(_, _, _))]: k::Term<TokenContents>,
) -> k::Term<TokenContents> {
    CheckTokenFunction(
        Kind::Helper(),
        ReadResourceFunction(function, scope),
        scope,
        owner,
        0,
        contents,
    )
}

#[k::function(partial, internal)]
pub fn CheckTokenFields(
    fields: k::Term<TokenFields>,
    scope: k::Term<Map<BindingName, Binding>>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

#[k::function(partial, internal)]
pub fn CheckTokenField(
    field: k::Term<TokenField>,
    scope: k::Term<Map<BindingName, Binding>>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for CheckTokenFields;
    token_fields_in_order: (Fields::MoreFields(head, rest), scope, contents) => CheckTokenFields(rest, scope, CheckTokenField(head, scope, contents));
}

#[k::equation]
fn last_token_field(
    field: TokenField,
    scope: Map,
    contents: TokenContents,
    k::term![CheckTokenFields(field, scope, contents)]: k::Term<TokenContents>,
) -> k::Term<TokenContents> {
    CheckTokenField(field, scope, contents)
}

k::equations! {
    for CheckTokenField;
    ordinary_token_field: (SourceField::TokenField(name, ty), scope, contents) => AddTokenField(IdentifierText(name), ty, false, scope, contents);
    indexed_token_field: (SourceField::IndexedTokenField(_, name, ty), scope, contents) => AddTokenField(IdentifierText(name), ty, true, scope, contents);
}

#[k::function(partial, internal)]
pub fn AddTokenField(
    name: k::Term<string::String>,
    annotation: k::Term<TypeAnnotation>,
    indexed: k::Term<Bool>,
    scope: k::Term<Map<BindingName, Binding>>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for AddTokenField;
    field_after_rejection: (_, _, _, _, Contents::Rejected(reason)) => Contents::Rejected(reason);
    field_after_unsupported: (_, _, _, _, Contents::Unsupported(reason)) => Contents::Unsupported(reason);
    #[k::requires(HasTokenField(name, fields))]
    duplicate_token_field: (name, _, _, _, Contents::Collected(fields, _, _)) => Contents::Rejected("duplicate-storage-field");
    #[k::equation(owise)]
    resolved_token_field: (name, annotation, indexed, scope, Contents::Collected(fields, members, lexical)) =>
        StoreAnnotatedTokenField(name, ScopedAnnotation(annotation, scope), indexed, fields, members, lexical);
}

#[k::function(total)]
fn HasTokenField(
    name: k::Term<string::String>,
    fields: k::Term<List<TypedTokenField>>,
) -> k::Term<Bool>;

k::equations! {
    for HasTokenField;
    next_token_field_name: (name, [Field::Field(field, _, _), rest @ ..]) =>
        string::eq(name, field) || HasTokenField(name, rest);
    no_token_field_name: (_, []) => false;
}

#[k::function(total)]
fn StoreAnnotatedTokenField(
    name: k::Term<string::String>,
    annotation: k::Term<AnnotationResolution>,
    indexed: k::Term<Bool>,
    fields: k::Term<List<TypedTokenField>>,
    members: k::Term<List<TypedTokenMember>>,
    storage: k::Term<Map<BindingName, Binding>>,
) -> k::Term<TokenContents>;

k::equations! {
    for StoreAnnotatedTokenField;
    known_token_annotation: (name, ResolvedAnnotation::Known(ty), indexed, fields, members, storage) =>
        StoreTokenField(name, ty, indexed, fields, members, storage);
    #[k::equation(owise)]
    unsupported_token_annotation: (_, _, _, _, _, _) => Contents::Unsupported("token-storage-field-type");
}

#[k::function(total, internal)]
pub fn StoreTokenField(
    name: k::Term<string::String>,
    ty: k::Term<ValueType>,
    indexed: k::Term<Bool>,
    fields: k::Term<List<TypedTokenField>>,
    members: k::Term<List<TypedTokenMember>>,
    storage: k::Term<Map<BindingName, Binding>>,
) -> k::Term<TokenContents> {
    if SupportsStoredValue(ty) {
        Contents::Collected(
            list::concat(fields, list::item(Field::Field(name, ty, indexed))),
            members,
            map::update(
                storage,
                name,
                BoundName::Bound(BindingPlace::Storage(name), Expected::Fixed(ty), true),
            ),
        )
    } else {
        Contents::Unsupported("token-storage-field-type")
    }
}

#[k::function(partial, internal)]
pub fn CheckTokenFunction(
    kind: k::Term<TokenMemberKind>,
    function: k::Term<ResourceFunction>,
    scope: k::Term<Map<BindingName, Binding>>,
    owner: k::Term<DeclarationId>,
    offset: k::Term<Int>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for CheckTokenFunction;
    checked_token_parameters: (kind, function @ MemberFunction::Function(name, params @ ParameterCheck::Ready(_, _), ResolvedAnnotation::Known(result), _),
        scope, owner, offset, Contents::Collected(fields, members, lexical)) =>
        CheckBoundTokenFunction(kind, function, scope, Contents::Collected(fields, members,
            BindFunction(IdentifierText(name), Callee::Local(DeclId::TokenMember(owner, offset + list::size(members))), result, params, lexical)));
    rejected_token_parameters: (_, MemberFunction::Function(_, ParameterCheck::Rejected(reason), _, _), _, _, _, _) => Contents::Rejected(reason);
    rejected_token_result: (_, MemberFunction::Function(_, ParameterCheck::Ready(_, _), ResolvedAnnotation::Rejected(reason), _), _, _, _, _) => Contents::Rejected(reason);
}

#[k::function(partial)]
fn CheckBoundTokenFunction(
    kind: k::Term<TokenMemberKind>,
    function: k::Term<ResourceFunction>,
    scope: k::Term<Map<BindingName, Binding>>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for CheckBoundTokenFunction;
    check_token_member_body: (kind, MemberFunction::Function(name, ParameterCheck::Ready(params, bindings), ResolvedAnnotation::Known(result), body),
        scope, contents @ Contents::Collected(_, _, lexical)) =>
        AppendTokenReport(kind, IdentifierText(name), params,
            CheckBracedBodyReportIn(body, result, map::update_all(map::update_all(scope, lexical), bindings), Mode::Ordinary()), contents);
}

#[k::function(partial, internal)]
pub fn AppendTokenMember(
    kind: k::Term<TokenMemberKind>,
    name: k::Term<string::String>,
    params: k::Term<List<TypedParameter>>,
    body: k::Term<CheckedBody>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for AppendTokenMember;
    checked_token_body: (kind, name, params, BodyCheck::Ready(result, body), Contents::Collected(fields, members, storage)) =>
        Contents::Collected(fields, list::concat(members, list::item(Member::Member(kind, name, params, result, body))), storage);
    rejected_token_body: (_, _, _, BodyCheck::Rejected(problem), _) => Contents::BodyRejected(problem);
    unsupported_token_body: (_, _, _, BodyCheck::Unsupported(reason), _) => Contents::Unsupported(reason);
}

#[k::function(partial, internal)]
pub fn CheckTokenCallbacks(
    methods: k::Term<AbiImplementations>,
    scope: k::Term<Map<BindingName, Binding>>,
    owner: k::Term<DeclarationId>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for CheckTokenCallbacks;
    start_callback_block: (methods, scope, owner, contents @ Contents::Collected(_, members, lexical)) =>
        FinishTokenCallbacks(CheckCallbackBodies(TokenCallbackList(methods), scope, owner, list::size(members),
            Contents::Collected([], [], lexical)), contents);
}

#[k::function(partial, internal)]
pub fn TokenCallbackList(source: k::Term<AbiImplementations>) -> k::Term<List<AbiImplementation>>;

k::equations! {
    for TokenCallbackList;
    callback_source_list: (ImplementationList::More(head, rest)) => list::concat(list::item(head), TokenCallbackList(rest));
}

#[k::equation]
fn last_callback_source(
    method: AbiImplementation,
    k::term![TokenCallbackList(method)]: k::Term<List>,
) -> k::Term<List> {
    list::item(method)
}

// Infer the whole implementation before comparing its checked signatures with the ABI.
#[k::function(partial)]
fn CheckCallbackBodies(
    methods: k::Term<List<AbiImplementation>>,
    scope: k::Term<Map<BindingName, Binding>>,
    owner: k::Term<DeclarationId>,
    offset: k::Term<Int>,
    checked: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

#[k::function(partial)]
fn CheckCallbackBody(
    function: k::Term<ResourceFunction>,
    scope: k::Term<Map<BindingName, Binding>>,
    owner: k::Term<DeclarationId>,
    offset: k::Term<Int>,
    checked: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for CheckCallbackBodies;
    previous_callback_warnings: (methods, scope, owner, offset, Contents::Reported(checked, warnings)) =>
        PrependTokenWarnings(CheckCallbackBodies(methods, scope, owner, offset, checked), warnings);
    next_callback: ([method, rest @ ..], scope, owner, offset, checked @ Contents::Collected(_, _, _)) =>
        CheckCallbackBodies(rest, scope, owner, offset, CheckCallbackBody(ReadResourceFunction(method, scope), scope, owner, offset, checked));
    all_callback_bodies_checked: ([], _, _, _, checked @ Contents::Collected(_, _, _)) => checked;
    prior_callback_rejection: (_, _, _, _, Contents::Rejected(reason)) => Contents::Rejected(reason);
    prior_callback_body_rejection: (_, _, _, _, Contents::BodyRejected(problem)) => Contents::BodyRejected(problem);
    prior_callback_unsupported: (_, _, _, _, Contents::Unsupported(reason)) => Contents::Unsupported(reason);
}

k::equations! {
    for CheckCallbackBody;
    check_callback_body: (function @ MemberFunction::Function(name, _, _, _), scope, owner, offset, checked) =>
        CheckTokenFunction(CallbackKind(IdentifierText(name)), function, scope, owner, offset, checked);
}

#[k::function(partial)]
fn FinishTokenCallbacks(
    checked: k::Term<TokenContents>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for FinishTokenCallbacks;
    preserve_callback_warnings: (Contents::Reported(checked, warnings), contents) =>
        PrependTokenWarnings(FinishTokenCallbacks(checked, contents), warnings);
    callback_signature_rejected: (Contents::Rejected(reason), _) => Contents::Rejected(reason);
    callback_body_rejected: (Contents::BodyRejected(problem), _) => Contents::BodyRejected(problem);
    callback_body_unsupported: (Contents::Unsupported(reason), _) => Contents::Unsupported(reason);
    validate_checked_callbacks: (Contents::Collected(_, callbacks, lexical), Contents::Collected(fields, members, _)) =>
        VerifyTokenCallbacks(callbacks, set::from_list(["attach", "detach"]),
            Contents::Collected(fields, list::concat(members, callbacks), lexical));
}

#[k::function(partial)]
fn VerifyTokenCallbacks(
    methods: k::Term<List<TypedTokenMember>>,
    remaining: k::Term<Set<string::String>>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for VerifyTokenCallbacks;
    #[k::requires(!set::contains(name, remaining))]
    wrong_callback_name: ([Member::Member(_, name, _, _, _), _rest @ ..], remaining, _) => Contents::Rejected("abi-method-not-found");
    #[k::requires(set::contains(name, remaining) && list::size(params) != 1)]
    wrong_callback_arity: ([Member::Member(_, name, params, _, _), _rest @ ..], remaining, _) => Contents::Rejected("call-argument-count");
    #[k::requires(set::contains(name, remaining) && list::size(params) == 1 && !kequal::eq(ParameterTypes(params, 0), list::item(AggregateType::AnyUtxo())))]
    wrong_callback_argument: ([Member::Member(_, name, params, _, _), _rest @ ..], remaining, _) => Contents::Rejected("call-argument-type");
    #[k::requires(set::contains(name, remaining) && list::size(params) == 1 && kequal::eq(ParameterTypes(params, 0), list::item(AggregateType::AnyUtxo())) && !kequal::eq(result, ResultType::Unit()))]
    wrong_callback_result: ([Member::Member(_, name, params, result, _), _rest @ ..], remaining, _) => Contents::Rejected("return-mismatch");
    #[k::requires(set::contains(name, remaining) && list::size(params) == 1 && kequal::eq(ParameterTypes(params, 0), list::item(AggregateType::AnyUtxo())))]
    checked_callback_signature: ([Member::Member(_, name, params, ResultType::Unit(), _), rest @ ..], remaining, contents) =>
        VerifyTokenCallbacks(rest, set::difference(remaining, set::item(name)), contents);
    #[k::requires(set::size(remaining) == 0)]
    complete_callbacks: ([], remaining, contents) => contents;
    #[k::requires(set::size(remaining) > 0)]
    missing_callback: ([], remaining, _) => Contents::Rejected("abi-method-not-found");
}

#[k::function(total, internal)]
pub fn CallbackKind(name: k::Term<string::String>) -> k::Term<TokenMemberKind> {
    if string::eq(name, "attach") {
        Kind::Attach()
    } else if string::eq(name, "detach") {
        Kind::Detach()
    } else {
        Kind::Helper()
    }
}

#[k::function(total, internal)]
pub fn PublishToken(
    name: k::Term<string::String>,
    contents: k::Term<TokenContents>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for PublishToken;
    reported_token: (name, Contents::Reported(contents, warnings)) =>
        DeclarationCheck::Reported(PublishToken(name, contents), WarningGroup::Token(name, warnings));
    checked_token: (name, Contents::Collected(fields, members, _)) => DeclarationCheck::Ready(Definition::Token(name, fields, members));
    rejected_token: (_, Contents::Rejected(reason)) => DeclarationCheck::Rejected(reason);
    rejected_token_member_body: (_, Contents::BodyRejected(problem)) => DeclarationCheck::BodyRejected(problem);
    unsupported_token: (_, Contents::Unsupported(reason)) => DeclarationCheck::Unsupported(reason);
}

#[k::function(partial)]
fn AppendTokenReport(
    kind: k::Term<TokenMemberKind>,
    name: k::Term<string::String>,
    params: k::Term<List<TypedParameter>>,
    report: k::Term<CheckedBodyReport>,
    contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for AppendTokenReport;
    clean_token_member: (kind, name, params, BodyReport::Checked(body, []), contents) =>
        AppendTokenMember(kind, name, params, body, contents);
    warned_token_member: (kind, name, params, BodyReport::Checked(body, [first, rest @ ..]), contents) =>
        Contents::Reported(AppendTokenMember(kind, name, params, body, contents),
            list::item(MemberWarning::TokenMember(kind, name, list::concat(list::item(first), rest))));
}

#[k::function(total)]
fn PrependTokenWarnings(
    contents: k::Term<TokenContents>,
    earlier: k::Term<List<MemberWarnings>>,
) -> k::Term<TokenContents>;

k::equations! {
    for PrependTokenWarnings;
    sequential_warnings: (Contents::Reported(contents, later), earlier) =>
        Contents::Reported(contents, list::concat(earlier, later));
    #[k::equation(owise)]
    first_token_warnings: (contents, earlier) => Contents::Reported(contents, earlier);
}
