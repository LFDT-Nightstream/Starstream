//! Check token declarations, member signatures, and storage-scoped bodies.

use crate::annotations::{AnnotationResolution, ResolvedAnnotation, ScopedAnnotation};
use crate::artifact::{BodyCheck, BodyReport, CheckBracedBodyReportIn, CheckedBody, CheckedBodyReport};
use crate::calls::BindFunction;
use crate::declaration::{DeclarationCheck, DefinitionResult, MemberWarning, MemberWarnings, WarningGroup};
use crate::names::IdentifierText;
use crate::parameters::{CheckResourceParameters, CheckedParameters, ParameterCheck, ParameterTypes};
use crate::plan::{Binding, BindingName, BindingPlace, BodyMode, BoundName, Mode, Qualified};
use crate::resource_scope::{HasWrittenResourceResult, MemberFunction, ReadResourceFunction, ResourceFunction, ResourceMemberId};
use crate::types::Expected;
use crate::validate::SupportsStoredValue;
use k::builtin::{Bool, Int, List, Map, Set, kequal, list, map, set, string};
use starstream_syntax::abi::{AbiImplementation, AbiImplementations, ImplementationList};
use starstream_syntax::token::{Field as SourceField, Fields, Part, Parts, TokenField, TokenFields, TokenPart, TokenParts};
use starstream_syntax::{SourceIdentifier, TypeAnnotation};
use starstream_typed_ast::call::{Callee, DeclKind, DeclarationId};
use starstream_typed_ast::token::{Field, Kind, Member, TokenMemberKind, TypedTokenField, TypedTokenMember};
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{Definition, TypedParameter};

k::sorts! { TokenShape; TokenContents; }

#[k::constructors(sort = TokenShape, result = k::KResult, internal)]
pub enum Shape {
    #[k::syntax("#tokenShape({has_mint}, {token_impls}, {annotated_mint})")]
    Summary { has_mint: Bool, token_impls: Int, annotated_mint: Bool },
}

#[k::function(partial, internal)]
pub fn CheckTokenDeclaration(
    name: k::Term<SourceIdentifier>, parts: k::Term<TokenParts>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<DefinitionResult> {
    CheckTokenShape(TokenShapeOf(parts, Shape::Summary(false, 0, false)), IdentifierText(name), parts, scope)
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
    shape: k::Term<TokenShape>, name: k::Term<string::String>, parts: k::Term<TokenParts>,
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
        PublishToken(name, CheckTokenParts(parts, OwnTokenType(map::get(scope, Qualified::Type(name))), scope,
            Contents::Collected([], [], map::empty())));
}

#[k::constructors(sort = TokenContents, result = k::KResult, internal)]
pub enum Contents {
    #[k::syntax("#reportedToken({result}, {warnings})")]
    Reported { result: TokenContents, warnings: List<MemberWarnings> },
    #[k::syntax("#collectedToken({fields}, {members}, {storage})")]
    Collected { fields: List<TypedTokenField>, members: List<TypedTokenMember>, storage: Map<BindingName, Binding> },
    #[k::syntax("#rejectedToken({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedToken({reason})")]
    Unsupported { reason: string::String },
}

#[k::function(partial, internal)]
pub fn TokenCallables(parts: k::Term<TokenParts>, owner: k::Term<DeclarationId>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial, internal)]
pub fn BindTokenPart(part: k::Term<TokenPart>, owner: k::Term<DeclarationId>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for TokenCallables;
    token_callable_parts: (Parts::MoreParts(head, rest), owner, scope) => TokenCallables(rest, owner, BindTokenPart(head, owner, scope));
}

#[k::equation]
fn last_token_callable(part: TokenPart, owner: DeclarationId, scope: Map,
    k::term![TokenCallables(part, owner, scope)]: k::Term<Map>,
) -> k::Term<Map> {
    BindTokenPart(part, owner, scope)
}

k::equations! {
    for BindTokenPart;
    register_burn: (Part::Burn(_, function), owner, scope) => BindBurn(ReadResourceFunction(function, scope), owner, scope);
    #[k::equation(owise)]
    token_part_does_not_export: (_, _, scope) => scope;
}

#[k::function(partial, internal)]
pub fn BindBurn(member: k::Term<ResourceFunction>, owner: k::Term<DeclarationId>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for BindBurn;
    burn_signature: (MemberFunction::Function(name, params, ResolvedAnnotation::Known(result), _), owner, scope) =>
        BindFunction(Qualified::Method(owner, IdentifierText(name)), Callee::TokenBurn(ResourceMemberId(owner, DeclKind::TokenBurn(), name)), result, params, scope);
    #[k::equation(owise)]
    unresolved_burn_result: (_, _, scope) => scope;
}

#[k::function(partial, internal)]
pub fn CheckTokenParts(parts: k::Term<TokenParts>, token: k::Term<ValueType>, scope: k::Term<Map<BindingName, Binding>>, contents: k::Term<TokenContents>) -> k::Term<TokenContents>;

#[k::function(partial, internal)]
pub fn CheckTokenPart(part: k::Term<TokenPart>, token: k::Term<ValueType>, scope: k::Term<Map<BindingName, Binding>>, contents: k::Term<TokenContents>) -> k::Term<TokenContents>;

k::equations! {
    for CheckTokenParts;
    token_parts_in_source_order: (Parts::MoreParts(head, rest), token, scope, contents) =>
        CheckTokenParts(rest, token, scope, CheckTokenPart(head, token, scope, contents));
}

#[k::equation]
fn last_checked_token_part(part: TokenPart, token: ValueType, scope: Map, contents: TokenContents,
    k::term![CheckTokenParts(part, token, scope, contents)]: k::Term<TokenContents>,
) -> k::Term<TokenContents> { CheckTokenPart(part, token, scope, contents) }

k::equations! {
    for CheckTokenPart;
    previous_token_warnings: (part, token, scope, Contents::Reported(contents, warnings)) =>
        PrependTokenWarnings(CheckTokenPart(part, token, scope, contents), warnings);
    rejected_token_prefix: (_, _, _, Contents::Rejected(reason)) => Contents::Rejected(reason);
    unsupported_token_prefix: (_, _, _, Contents::Unsupported(reason)) => Contents::Unsupported(reason);
    token_storage: (Part::TokenStorage(fields), _, scope, contents @ Contents::Collected(_, _, _)) => CheckTokenFields(fields, scope, contents);
    empty_token_storage: (Part::EmptyTokenStorage(), _, _, contents @ Contents::Collected(_, _, _)) => contents;
    mint_body: (Part::Mint(_, function), token, scope, contents @ Contents::Collected(_, _, storage)) =>
        RejectOwnTokenParameter(ReadResourceFunction(function, scope), token,
            CheckTokenFunction(Kind::Mint(), ReadResourceFunction(function, scope), map::update_all(scope, storage), contents));
    burn_body: (Part::Burn(_, function), _, scope, contents @ Contents::Collected(_, _, storage)) =>
        CheckTokenFunction(Kind::Burn(), ReadResourceFunction(function, scope), map::update_all(scope, storage), contents);
    #[k::requires(string::eq(IdentifierText(abi), "Token"))]
    token_callbacks: (Part::TokenAbiImpl(abi, methods), _, scope, contents @ Contents::Collected(_, _, storage)) =>
        CheckTokenCallbacks(methods, map::update_all(scope, storage), set::from_list(["attach", "detach"]), contents);
    #[k::requires(string::eq(IdentifierText(abi), "Token"))]
    empty_token_callbacks: (Part::TokenAbiImplEmpty(abi), _, _, Contents::Collected(_, _, _)) => Contents::Rejected("abi-method-not-found");
    #[k::equation(owise)]
    unsupported_token_abi: (_, _, _, _) => Contents::Unsupported("token-abi");
}

#[k::function(partial)]
fn OwnTokenType(binding: k::Term<Binding>) -> k::Term<ValueType>;

k::equations! {
    for OwnTokenType;
    declared_token_type: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(ty), _)) => ty;
}

/// Rejects a checked `mint fn` that takes a value of its own token type.
#[k::function(partial)]
fn RejectOwnTokenParameter(function: k::Term<ResourceFunction>, token: k::Term<ValueType>, checked: k::Term<TokenContents>) -> k::Term<TokenContents>;

k::equations! {
    for RejectOwnTokenParameter;
    #[k::requires(list::contains(token, ParameterTypes(params, 0)))]
    collected_mint_takes_token: (MemberFunction::Function(_, ParameterCheck::Ready(params, _), _, _), token, Contents::Collected(_, _, _)) =>
        Contents::Rejected("mint-own-token");
    #[k::requires(list::contains(token, ParameterTypes(params, 0)))]
    reported_mint_takes_token: (MemberFunction::Function(_, ParameterCheck::Ready(params, _), _, _), token, Contents::Reported(_, _)) =>
        Contents::Rejected("mint-own-token");
    #[k::equation(owise)]
    checked_mint: (_, _, checked) => checked;
}

#[k::equation]
fn check_token_helper(function: AbiImplementation, scope: Map, contents: TokenContents, storage: Map,
    k::term![CheckTokenPart(function, _, scope, contents @ Contents::Collected(_, _, storage))]: k::Term<TokenContents>,
) -> k::Term<TokenContents> {
    CheckTokenFunction(Kind::Helper(), ReadResourceFunction(function, scope), map::update_all(scope, storage), contents)
}

#[k::function(partial, internal)]
pub fn CheckTokenFields(fields: k::Term<TokenFields>, scope: k::Term<Map<BindingName, Binding>>, contents: k::Term<TokenContents>) -> k::Term<TokenContents>;

#[k::function(partial, internal)]
pub fn CheckTokenField(field: k::Term<TokenField>, scope: k::Term<Map<BindingName, Binding>>, contents: k::Term<TokenContents>) -> k::Term<TokenContents>;

k::equations! {
    for CheckTokenFields;
    token_fields_in_order: (Fields::MoreFields(head, rest), scope, contents) => CheckTokenFields(rest, scope, CheckTokenField(head, scope, contents));
}

#[k::equation]
fn last_token_field(field: TokenField, scope: Map, contents: TokenContents,
    k::term![CheckTokenFields(field, scope, contents)]: k::Term<TokenContents>,
) -> k::Term<TokenContents> { CheckTokenField(field, scope, contents) }

k::equations! {
    for CheckTokenField;
    ordinary_token_field: (SourceField::TokenField(name, ty), scope, contents) => AddTokenField(IdentifierText(name), ty, false, scope, contents);
    indexed_token_field: (SourceField::IndexedTokenField(_, name, ty), scope, contents) => AddTokenField(IdentifierText(name), ty, true, scope, contents);
}

#[k::function(partial, internal)]
pub fn AddTokenField(name: k::Term<string::String>, annotation: k::Term<TypeAnnotation>, indexed: k::Term<Bool>,
    scope: k::Term<Map<BindingName, Binding>>, contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for AddTokenField;
    field_after_rejection: (_, _, _, _, Contents::Rejected(reason)) => Contents::Rejected(reason);
    field_after_unsupported: (_, _, _, _, Contents::Unsupported(reason)) => Contents::Unsupported(reason);
    #[k::requires(map::in_keys(name, storage))]
    duplicate_token_field: (name, _, _, _, Contents::Collected(_, _, storage)) => Contents::Rejected("duplicate-storage-field");
    #[k::requires(!map::in_keys(name, storage))]
    resolved_token_field: (name, annotation, indexed, scope, Contents::Collected(fields, members, storage)) =>
        StoreAnnotatedTokenField(name, ScopedAnnotation(annotation, scope), indexed, fields, members, storage);
}

#[k::function(total)]
fn StoreAnnotatedTokenField(
    name: k::Term<string::String>, annotation: k::Term<AnnotationResolution>, indexed: k::Term<Bool>,
    fields: k::Term<List<TypedTokenField>>, members: k::Term<List<TypedTokenMember>>, storage: k::Term<Map<BindingName, Binding>>,
) -> k::Term<TokenContents>;

k::equations! {
    for StoreAnnotatedTokenField;
    known_token_annotation: (name, ResolvedAnnotation::Known(ty), indexed, fields, members, storage) =>
        StoreTokenField(name, ty, indexed, fields, members, storage);
    #[k::equation(owise)]
    unsupported_token_annotation: (_, _, _, _, _, _) => Contents::Unsupported("token-storage-field-type");
}

#[k::function(total, internal)]
pub fn StoreTokenField(name: k::Term<string::String>, ty: k::Term<ValueType>, indexed: k::Term<Bool>,
    fields: k::Term<List<TypedTokenField>>, members: k::Term<List<TypedTokenMember>>, storage: k::Term<Map<BindingName, Binding>>,
) -> k::Term<TokenContents> {
    if SupportsStoredValue(ty) {
        Contents::Collected(list::concat(fields, list::item(Field::Field(name, ty, indexed))), members,
            map::update(storage, name, BoundName::Bound(BindingPlace::Storage(name), Expected::Fixed(ty), true)))
    } else {
        Contents::Unsupported("token-storage-field-type")
    }
}

#[k::function(partial, internal)]
pub fn CheckTokenFunction(kind: k::Term<TokenMemberKind>, function: k::Term<ResourceFunction>, scope: k::Term<Map<BindingName, Binding>>, contents: k::Term<TokenContents>) -> k::Term<TokenContents>;

k::equations! {
    for CheckTokenFunction;
    checked_token_parameters: (kind, MemberFunction::Function(name, ParameterCheck::Ready(params, bindings), ResolvedAnnotation::Known(result), body), scope, contents) =>
        AppendTokenReport(kind, IdentifierText(name), params,
            CheckBracedBodyReportIn(body, result, map::update_all(scope, bindings), TokenBodyMode(kind)), contents);
    rejected_token_parameters: (_, MemberFunction::Function(_, ParameterCheck::Rejected(reason), _, _), _, _) => Contents::Rejected(reason);
    unsupported_token_parameters: (_, MemberFunction::Function(_, ParameterCheck::Unsupported(), _, _), _, _) => Contents::Unsupported("token-parameter-type");
    rejected_token_result: (_, MemberFunction::Function(_, ParameterCheck::Ready(_, _), ResolvedAnnotation::Rejected(reason), _), _, _) => Contents::Rejected(reason);
    unsupported_token_result: (_, MemberFunction::Function(_, ParameterCheck::Ready(_, _), ResolvedAnnotation::Unsupported(), _), _, _) => Contents::Unsupported("token-result-type");
}

#[k::function(total)]
fn TokenBodyMode(kind: k::Term<TokenMemberKind>) -> k::Term<BodyMode>;

k::equations! {
    for TokenBodyMode;
    attach_hook: (Kind::Attach()) => Mode::TokenHook();
    detach_hook: (Kind::Detach()) => Mode::TokenHook();
    #[k::equation(owise)]
    ordinary_token_member: (_) => Mode::Ordinary();
}

#[k::function(partial, internal)]
pub fn AppendTokenMember(kind: k::Term<TokenMemberKind>, name: k::Term<string::String>, params: k::Term<List<TypedParameter>>,
    body: k::Term<CheckedBody>, contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for AppendTokenMember;
    checked_token_body: (kind, name, params, BodyCheck::Ready(result, body), Contents::Collected(fields, members, storage)) =>
        Contents::Collected(fields, list::concat(members, list::item(Member::Member(kind, name, params, result, body))), storage);
    rejected_token_body: (_, _, _, BodyCheck::Rejected(reason), _) => Contents::Rejected(crate::types::ProblemReason(reason));
    unsupported_token_body: (_, _, _, BodyCheck::Unsupported(reason), _) => Contents::Unsupported(reason);
}

#[k::function(partial, internal)]
pub fn CheckTokenCallbacks(methods: k::Term<AbiImplementations>, scope: k::Term<Map<BindingName, Binding>>,
    remaining: k::Term<Set<string::String>>, contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

#[k::function(partial, internal)]
pub fn CheckTokenCallback(function: k::Term<ResourceFunction>, scope: k::Term<Map<BindingName, Binding>>,
    remaining: k::Term<Set<string::String>>, contents: k::Term<TokenContents>, rest: k::Term<List<AbiImplementation>>,
) -> k::Term<TokenContents>;

#[k::function(partial, internal)]
pub fn TokenCallbackList(source: k::Term<AbiImplementations>) -> k::Term<List<AbiImplementation>>;

k::equations! {
    for TokenCallbackList;
    callback_source_list: (ImplementationList::More(head, rest)) => list::concat(list::item(head), TokenCallbackList(rest));
}

#[k::equation]
fn last_callback_source(method: AbiImplementation,
    k::term![TokenCallbackList(method)]: k::Term<List>,
) -> k::Term<List> { list::item(method) }

k::equations! {
    for CheckTokenCallbacks;
    read_callback_list: (methods, scope, remaining, contents) => CheckCallbackList(TokenCallbackList(methods), scope, remaining, contents);
}

#[k::function(partial, internal)]
pub fn CheckCallbackList(methods: k::Term<List<AbiImplementation>>, scope: k::Term<Map<BindingName, Binding>>,
    remaining: k::Term<Set<string::String>>, contents: k::Term<TokenContents>,
) -> k::Term<TokenContents>;

k::equations! {
    for CheckCallbackList;
    previous_callback_warnings: (methods, scope, remaining, Contents::Reported(contents, warnings)) =>
        PrependTokenWarnings(CheckCallbackList(methods, scope, remaining, contents), warnings);
    next_callback: ([method, rest @ ..], scope, remaining, contents @ Contents::Collected(_, _, _)) =>
        CheckTokenCallback(ReadResourceFunction(method, scope), scope, remaining, contents, rest);
    #[k::requires(set::size(remaining) == 0)]
    complete_callbacks: ([], _, remaining, contents @ Contents::Collected(_, _, _)) => contents;
    #[k::requires(set::size(remaining) > 0)]
    missing_callback: ([], _, remaining, Contents::Collected(_, _, _)) => Contents::Rejected("abi-method-not-found");
    prior_callback_rejection: (_, _, _, Contents::Rejected(reason)) => Contents::Rejected(reason);
    prior_callback_unsupported: (_, _, _, Contents::Unsupported(reason)) => Contents::Unsupported(reason);
}

k::equations! {
    for CheckTokenCallback;
    #[k::requires(!set::contains(IdentifierText(name), remaining))]
    wrong_callback_name: (MemberFunction::Function(name, _, _, _), _, remaining, _, _) => Contents::Rejected("abi-method-not-found");
    #[k::requires(set::contains(IdentifierText(name), remaining))]
    callback_parameters_rejected: (MemberFunction::Function(name, ParameterCheck::Rejected(reason), _, _), _, remaining, _, _) => Contents::Rejected(reason);
    #[k::requires(set::contains(IdentifierText(name), remaining))]
    callback_parameters_unsupported: (MemberFunction::Function(name, ParameterCheck::Unsupported(), _, _), _, remaining, _, _) => Contents::Unsupported("token-parameter-type");
    #[k::requires(set::contains(IdentifierText(name), remaining))]
    callback_result_rejected: (MemberFunction::Function(name, ParameterCheck::Ready(_, _), ResolvedAnnotation::Rejected(reason), _), _, remaining, _, _) => Contents::Rejected(reason);
    #[k::requires(set::contains(IdentifierText(name), remaining))]
    callback_result_unsupported: (MemberFunction::Function(name, ParameterCheck::Ready(_, _), ResolvedAnnotation::Unsupported(), _), _, remaining, _, _) => Contents::Unsupported("token-result-type");
    #[k::requires(set::contains(IdentifierText(name), remaining) && list::size(params) != 1)]
    wrong_callback_arity: (MemberFunction::Function(name, ParameterCheck::Ready(params, _), ResolvedAnnotation::Known(_), _), _, remaining, _, _) => Contents::Rejected("call-argument-count");
    #[k::requires(set::contains(IdentifierText(name), remaining) && list::size(params) == 1 && !kequal::eq(ParameterTypes(params, 0), list::item(AggregateType::AnyUtxo())))]
    wrong_callback_argument: (MemberFunction::Function(name, ParameterCheck::Ready(params, _), ResolvedAnnotation::Known(_), _), _, remaining, _, _) => Contents::Rejected("call-argument-type");
    #[k::requires(set::contains(IdentifierText(name), remaining) && list::size(params) == 1 && kequal::eq(ParameterTypes(params, 0), list::item(AggregateType::AnyUtxo())) && !kequal::eq(result, AggregateType::Unit()))]
    wrong_callback_result: (MemberFunction::Function(name, ParameterCheck::Ready(params, _), ResolvedAnnotation::Known(result), _), _, remaining, _, _) => Contents::Rejected("return-mismatch");
    #[k::requires(set::contains(IdentifierText(name), remaining) && list::size(params) == 1 && kequal::eq(ParameterTypes(params, 0), list::item(AggregateType::AnyUtxo())))]
    checked_callback_signature: (function @ MemberFunction::Function(name, ParameterCheck::Ready(params, _), ResolvedAnnotation::Known(AggregateType::Unit()), _), scope, remaining, contents, rest) =>
        CheckCallbackList(rest, scope, set::difference(remaining, set::item(IdentifierText(name))),
            CheckTokenFunction(CallbackKind(IdentifierText(name)), function, scope, contents));
}

#[k::function(total, internal)]
pub fn CallbackKind(name: k::Term<string::String>) -> k::Term<TokenMemberKind> {
    if string::eq(name, "attach") { Kind::Attach() } else { Kind::Detach() }
}

#[k::function(total, internal)]
pub fn PublishToken(name: k::Term<string::String>, contents: k::Term<TokenContents>) -> k::Term<DefinitionResult>;

k::equations! {
    for PublishToken;
    reported_token: (name, Contents::Reported(contents, warnings)) =>
        DeclarationCheck::Reported(PublishToken(name, contents), WarningGroup::Token(name, warnings));
    checked_token: (name, Contents::Collected(fields, members, _)) => DeclarationCheck::Ready(Definition::Token(name, fields, members));
    rejected_token: (_, Contents::Rejected(reason)) => DeclarationCheck::Rejected(reason);
    unsupported_token: (_, Contents::Unsupported(reason)) => DeclarationCheck::Unsupported(reason);
}

#[k::function(partial)]
fn AppendTokenReport(
    kind: k::Term<TokenMemberKind>, name: k::Term<string::String>, params: k::Term<List<TypedParameter>>,
    report: k::Term<CheckedBodyReport>, contents: k::Term<TokenContents>,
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
    contents: k::Term<TokenContents>, earlier: k::Term<List<MemberWarnings>>,
) -> k::Term<TokenContents>;

k::equations! {
    for PrependTokenWarnings;
    sequential_warnings: (Contents::Reported(contents, later), earlier) =>
        Contents::Reported(contents, list::concat(earlier, later));
    #[k::equation(owise)]
    first_token_warnings: (contents, earlier) => Contents::Reported(contents, earlier);
}
