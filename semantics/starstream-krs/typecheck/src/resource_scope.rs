//! Register concrete resource identities, callable methods, and event signatures.

use crate::annotations::{AnnotationResolution, ResolvedAnnotation, ScopedAnnotation};
use crate::calls::{BindFunction, CallableRegistration, Callables, SignatureError, SignatureIssue};
use crate::invoke::{AbiMethodResult, FindBinding};
use crate::names::IdentifierText;
use crate::parameters::{
    CheckParameters, CheckResourceParameters, CheckedParameters, FormalAnnotationsResolved, ParameterCheck, ParameterTypes,
};
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Qualified};
use crate::source_yields::{CollectResourceYields, SourceYield, WrittenYield};
use crate::types::Expected;
use crate::token::TokenCallables;
use k::builtin::{Bool, Int, List, Map, Set, list, map, set, string};
use starstream_syntax::abi::{
    AbiDeclaration, AbiImplementation, AbiImplementations, AbiSignatures, Implementation, ImplementationList,
    Signature, SignatureList, YieldAbiList, YieldAbis,
};
use starstream_syntax::utxo::{Member, Utxo, UtxoMemberList, UtxoMembers};
use starstream_syntax::token::{Part, Parts, Token, TokenParts};
use starstream_syntax::{BracedBlock, BracedBlockSyntax, SourceDeclarations, SourceIdentifier, SourceProgram};
use starstream_typed_ast::call::{Callee, DeclId, DeclKind, DeclarationId};
use starstream_typed_ast::abi::{AbiMethod, TypedAbiMethod};
use starstream_typed_ast::value_type::AggregateType;
use starstream_typed_ast::{Definition, TypedDefinition};

k::sorts! { ResourceFunction; }

#[k::constructors(sort = ResourceFunction, result = k::KResult, internal)]
pub enum MemberFunction {
    #[k::syntax("#sourceResourceFunction({name}, {parameters}, {result}, {body})")]
    Function { name: SourceIdentifier, parameters: CheckedParameters, result: AnnotationResolution, body: BracedBlock },
}

#[k::function(partial, internal)]
pub fn ReadResourceFunction(function: k::Term<AbiImplementation>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<ResourceFunction>;

#[k::function(total, internal)]
pub fn HasWrittenResourceResult(function: k::Term<AbiImplementation>) -> k::Term<Bool>;

k::equations! {
    for HasWrittenResourceResult;
    result: (Implementation::ValueBody(_, _, _)) => true;
    result_with_formals: (Implementation::ValueBodyWithParameters(_, _, _, _)) => true;
    empty_result: (Implementation::EmptyValueBody(_, _)) => true;
    empty_result_with_formals: (Implementation::EmptyValueBodyWithParameters(_, _, _)) => true;
    #[k::equation(owise)]
    implicit_unit: (_) => false;
}

k::equations! {
    for ReadResourceFunction;
    unit_member: (Implementation::UnitBody(name, body), _) =>
        MemberFunction::Function(name, ParameterCheck::Ready([], map::empty()),
            ResolvedAnnotation::Known(AggregateType::Unit()), BracedBlockSyntax::Block(body));
    empty_member: (Implementation::EmptyBody(name), _) =>
        MemberFunction::Function(name, ParameterCheck::Ready([], map::empty()),
            ResolvedAnnotation::Known(AggregateType::Unit()), BracedBlockSyntax::EmptyBlock());
    unit_member_with_parameters: (Implementation::UnitBodyWithParameters(name, params, body), scope) =>
        MemberFunction::Function(name, CheckResourceParameters(params, scope, ParameterCheck::Ready([], map::empty())),
            ResolvedAnnotation::Known(AggregateType::Unit()), BracedBlockSyntax::Block(body));
    empty_member_with_parameters: (Implementation::EmptyBodyWithParameters(name, params), scope) =>
        MemberFunction::Function(name, CheckResourceParameters(params, scope, ParameterCheck::Ready([], map::empty())),
            ResolvedAnnotation::Known(AggregateType::Unit()), BracedBlockSyntax::EmptyBlock());
    value_member: (Implementation::ValueBody(name, result, body), scope) =>
        MemberFunction::Function(name, ParameterCheck::Ready([], map::empty()),
            ScopedAnnotation(result, scope), BracedBlockSyntax::Block(body));
    empty_value_member: (Implementation::EmptyValueBody(name, result), scope) =>
        MemberFunction::Function(name, ParameterCheck::Ready([], map::empty()),
            ScopedAnnotation(result, scope), BracedBlockSyntax::EmptyBlock());
    value_member_with_parameters: (Implementation::ValueBodyWithParameters(name, params, result, body), scope) =>
        MemberFunction::Function(name, CheckResourceParameters(params, scope, ParameterCheck::Ready([], map::empty())),
            ScopedAnnotation(result, scope), BracedBlockSyntax::Block(body));
    empty_value_member_with_parameters: (Implementation::EmptyValueBodyWithParameters(name, params, result), scope) =>
        MemberFunction::Function(name, CheckResourceParameters(params, scope, ParameterCheck::Ready([], map::empty())),
            ScopedAnnotation(result, scope), BracedBlockSyntax::EmptyBlock());
}

#[k::function(partial, internal)]
pub fn ModuleEvents(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial, internal)]
pub fn ResourceMemberId(
    owner: k::Term<DeclarationId>,
    kind: k::Term<starstream_typed_ast::call::DeclarationKind>,
    name: k::Term<SourceIdentifier>,
) -> k::Term<DeclarationId>;

k::equations! {
    for ResourceMemberId;
    qualify_member: (DeclId::Declared(module, _, resource), kind, name) =>
        DeclId::Declared(module, kind, string::concat(resource, string::concat("::", IdentifierText(name))));
}

k::equations! {
    for ModuleEvents;
    module_event_declarations: (SourceDeclarations::More(head, rest), module, bindings) =>
        ModuleEvents(rest, module, ModuleEvents(head, module, bindings));
    abi_events: (AbiDeclaration::Declare(name, signatures), module, bindings) =>
        RegisterEvents(signatures, module, IdentifierText(name), bindings);
    #[k::equation(owise)]
    non_event_declaration: (_, _, bindings) => bindings;
}

/// Signatures of public methods are resolved before publishing the UTXO type.
#[k::function(partial, internal)]
pub fn ResourcePublicSignatures(
    declaration: k::Term<SourceProgram>, owner: k::Term<DeclarationId>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<CallableRegistration>;

k::equations! {
    for ResourcePublicSignatures;
    utxo_public_signatures: (Utxo::Declaration(_, members), owner, scope) =>
        RegisterPublicMembers(members, owner, scope, Callables::Registered(map::empty(), [], []));
    #[k::equation(owise)]
    no_public_signatures: (_, _, _) => Callables::Registered(map::empty(), [], []);
}

#[k::function(partial)]
fn RegisterPublicMembers(
    members: k::Term<UtxoMembers>, owner: k::Term<DeclarationId>, scope: k::Term<Map<BindingName, Binding>>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

k::equations! {
    for RegisterPublicMembers;
    after_public_signature_failure: (_, _, _, registration @ Callables::Registered(_, _, [_, ..])) => registration;
    remaining_public_members: (UtxoMemberList::More(head, rest), owner, scope, registration @ Callables::Registered(_, _, [])) =>
        RegisterPublicMembers(rest, owner, scope, RegisterPublicMembers(head, owner, scope, registration));
    unit_method: (Member::UnitMethod(name, _), owner, _, registration @ Callables::Registered(_, _, [])) =>
        RegisterPublicMethod(name, ResolvedAnnotation::Known(AggregateType::Unit()),
            ParameterCheck::Ready([], map::empty()), owner, registration);
    value_method: (Member::Method(name, result, _), owner, scope, registration @ Callables::Registered(_, _, [])) =>
        RegisterPublicMethod(name, ScopedAnnotation(result, scope), ParameterCheck::Ready([], map::empty()), owner, registration);
    parameterized_unit_method: (Member::UnitMethodWithParameters(name, params, _), owner, scope,
        registration @ Callables::Registered(_, _, [])) =>
        RegisterPublicMethod(name, ResolvedAnnotation::Known(AggregateType::Unit()),
            CheckResourceParameters(params, scope, ParameterCheck::Ready([], map::empty())), owner, registration);
    parameterized_value_method: (Member::MethodWithParameters(name, params, result, _), owner, scope,
        registration @ Callables::Registered(_, _, [])) =>
        RegisterPublicMethod(name, ScopedAnnotation(result, scope),
            CheckResourceParameters(params, scope, ParameterCheck::Ready([], map::empty())), owner, registration);
    #[k::equation(owise)]
    non_public_member: (_, _, _, registration) => registration;
}

#[k::function(partial)]
fn RegisterPublicMethod(
    name: k::Term<SourceIdentifier>, result: k::Term<AnnotationResolution>, parameters: k::Term<CheckedParameters>,
    owner: k::Term<DeclarationId>, registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

k::equations! {
    for RegisterPublicMethod;
    checked_public_signature: (name, ResolvedAnnotation::Known(result), parameters @ ParameterCheck::Ready(_, _),
        owner, Callables::Registered(methods, names, issues)) =>
        Callables::Registered(BindFunction(Qualified::Method(owner, IdentifierText(name)),
            Callee::Method(ResourceMemberId(owner, DeclKind::Method(), name)), result, parameters, methods), names, issues);
    #[k::equation(owise)]
    public_signature_issue: (name, result, parameters, _, registration) =>
        RegisterMemberAnnotationIssue(name, parameters, FormalAnnotationsResolved(parameters), result, registration);
}

#[k::function(partial, internal)]
pub fn RegisterResourceCallables(
    declaration: k::Term<SourceProgram>, owner: k::Term<DeclarationId>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

k::equations! {
    for RegisterResourceCallables;
    utxo_callables: (Utxo::Declaration(_, members), owner, Callables::Registered(scope, names, issues)) =>
        PublishConstructors(CollectConstructors(members, owner, scope, Callables::Registered(map::empty(), [], [])),
            owner, PublishExposedAbis(AlwaysYieldedAbis(CollectResourceYields(members), scope), owner, scope), names, issues);
    token_callables: (Token::Token(_, _, parts), owner, Callables::Registered(scope, names, issues)) =>
        PublishConstructors(CollectMintConstructors(parts, owner, scope, Callables::Registered(map::empty(), [], [])),
            owner, TokenCallables(parts, owner, scope), names, issues);
    empty_utxo: (Utxo::EmptyUtxo(_), owner, Callables::Registered(scope, names, issues)) =>
        PublishConstructors(Callables::Registered(map::empty(), [], []), owner, scope, names, issues);
}

#[k::function(partial)]
fn CollectConstructors(
    members: k::Term<UtxoMembers>, owner: k::Term<DeclarationId>, scope: k::Term<Map<BindingName, Binding>>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

k::equations! {
    for CollectConstructors;
    after_constructor_signature_failure: (_, _, _, registration @ Callables::Registered(_, _, [_, ..])) => registration;
    remaining_constructors: (UtxoMemberList::More(head, rest), owner, scope, registration @ Callables::Registered(_, _, [])) =>
        CollectConstructors(rest, owner, scope, CollectConstructors(head, owner, scope, registration));
    constructor: (Member::Constructor(_, function), owner, scope, registration @ Callables::Registered(_, _, [])) =>
        RegisterConstructorSignature(ReadResourceFunction(function, scope), owner, registration);
    #[k::equation(owise)]
    non_constructor_member: (_, _, _, registration) => registration;
}

#[k::function(partial)]
fn CollectMintConstructors(
    parts: k::Term<TokenParts>, owner: k::Term<DeclarationId>, scope: k::Term<Map<BindingName, Binding>>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

k::equations! {
    for CollectMintConstructors;
    after_mint_signature_failure: (_, _, _, registration @ Callables::Registered(_, _, [_, ..])) => registration;
    remaining_token_parts: (Parts::MoreParts(head, rest), owner, scope, registration @ Callables::Registered(_, _, [])) =>
        CollectMintConstructors(rest, owner, scope, CollectMintConstructors(head, owner, scope, registration));
    mint_constructor: (Part::Mint(_, function), owner, scope, registration @ Callables::Registered(_, _, [])) =>
        RegisterConstructorSignature(ReadResourceFunction(function, scope), owner, registration);
    #[k::equation(owise)]
    other_token_part: (_, _, _, registration) => registration;
}

#[k::function(total)]
fn PublishConstructors(
    constructors: k::Term<CallableRegistration>, owner: k::Term<DeclarationId>,
    scope: k::Term<Map<BindingName, Binding>>, names: k::Term<List<string::String>>, issues: k::Term<List<SignatureIssue>>,
) -> k::Term<CallableRegistration>;

k::equations! {
    for PublishConstructors;
    complete_namespace: (Callables::Registered(members, _, []), owner, scope, names, issues) =>
        Callables::Registered(map::update(scope, Qualified::ConstructorNamespace(owner), BoundName::Namespace(members)), names, issues);
    invalid_namespace: (Callables::Registered(_, _, [issue, rest @ ..]), _, scope, names, issues) =>
        Callables::Registered(scope, names, list::concat(issues, list::concat(list::item(issue), rest)));
}

#[k::function(partial)]
fn AlwaysYieldedAbis(
    yields: k::Term<List<SourceYield>>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<List<DeclarationId>>;

#[k::function(partial)]
fn IntersectLaterYields(
    yields: k::Term<List<SourceYield>>, abis: k::Term<List<DeclarationId>>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<List<DeclarationId>>;

#[k::function(partial)]
fn KeepYieldedAbis(ordered: k::Term<List<DeclarationId>>, yielded: k::Term<Set<DeclarationId>>) -> k::Term<List<DeclarationId>>;

k::equations! {
    for AlwaysYieldedAbis;
    no_yield: ([], _) => [];
    first_yield: ([first, rest @ ..], scope) => IntersectLaterYields(rest, ResolveWrittenYield(first, scope), scope);
}

k::equations! {
    for IntersectLaterYields;
    all_yields: ([], abis, _) => abis;
    next_yield: ([yielded, rest @ ..], abis, scope) =>
        IntersectLaterYields(rest, KeepYieldedAbis(abis, set::from_list(ResolveWrittenYield(yielded, scope))), scope);
}

k::equations! {
    for KeepYieldedAbis;
    no_candidates: ([], _) => [];
    #[k::requires(set::contains(abi, yielded))]
    retain_candidate: ([abi, rest @ ..], yielded) => list::concat(list::item(abi), KeepYieldedAbis(rest, yielded));
    #[k::requires(!set::contains(abi, yielded))]
    discard_candidate: ([abi, rest @ ..], yielded) => KeepYieldedAbis(rest, yielded);
}

#[k::function(partial)]
fn ResolveWrittenYield(yielded: k::Term<SourceYield>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<List<DeclarationId>>;

#[k::function(partial)]
fn ResolveYieldNames(names: k::Term<YieldAbis>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<List<DeclarationId>>;

#[k::function(total)]
fn ResolvedAbiIdentity(binding: k::Term<Binding>) -> k::Term<List<DeclarationId>>;

k::equations! {
    for ResolveWrittenYield;
    bare_yield: (WrittenYield::Bare(), _) => [];
    annotated_yield: (WrittenYield::Annotated(operands), scope) => ResolveYieldNames(operands, scope);
}

k::equations! {
    for ResolveYieldNames;
    additional_name: (YieldAbiList::More(name, rest), scope) =>
        list::concat(ResolveYieldNames(name, scope), ResolveYieldNames(rest, scope));
    trailing_comma: (YieldAbiList::TrailingAbi(name), scope) => ResolveYieldNames(name, scope);
}

#[k::equation]
fn final_yield_name(
    name: SourceIdentifier, scope: Map,
    k::term![ResolveYieldNames(name, scope)]: k::Term<List>,
) -> k::Term<List> {
    ResolvedAbiIdentity(FindBinding(scope, Qualified::Abi(IdentifierText(name))))
}

k::equations! {
    for ResolvedAbiIdentity;
    resolved_abi: (BoundName::Bound(BindingPlace::AbiDeclaration(_), Expected::Fixed(AggregateType::Abi(abi)), _)) => list::item(abi);
    // Body checking reports unavailable yield operands at their original location.
    #[k::equation(owise)]
    unresolved_abi: (_) => [];
}

#[k::function(partial)]
fn PublishExposedAbis(
    abis: k::Term<List<DeclarationId>>, owner: k::Term<DeclarationId>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial)]
fn PublishExposedAbi(
    binding: k::Term<Binding>, abi: k::Term<DeclarationId>, owner: k::Term<DeclarationId>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial)]
fn PublishExposedMethods(
    methods: k::Term<List<TypedAbiMethod>>, index: k::Term<Int>, abi: k::Term<DeclarationId>, owner: k::Term<DeclarationId>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial)]
fn PublishExposedMethod(
    method: k::Term<TypedAbiMethod>, abi: k::Term<DeclarationId>, owner: k::Term<DeclarationId>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for PublishExposedAbis;
    all_exposed_abis: ([], _, scope) => scope;
    next_exposed_abi: ([abi, rest @ ..], owner, scope) =>
        PublishExposedAbis(rest, owner, PublishExposedAbi(FindBinding(scope, Qualified::AbiIdentity(abi)), abi, owner, scope));
}

k::equations! {
    for PublishExposedAbi;
    exposed_declaration: (BoundName::Bound(BindingPlace::AbiDeclaration(methods), _, _), abi, owner, scope) =>
        PublishExposedMethods(methods, 0, abi, owner, scope);
}

k::equations! {
    for PublishExposedMethods;
    #[k::requires(index < list::size(methods))]
    next_exposed_method: (methods, index, abi, owner, scope) =>
        PublishExposedMethods(methods, index + 1, abi, owner, PublishExposedMethod(list::get(methods, index), abi, owner, scope));
    #[k::requires(index == list::size(methods))]
    all_exposed_methods: (methods, index, _, _, scope) => scope;
}

k::equations! {
    for PublishExposedMethod;
    #[k::requires(map::in_keys(Qualified::Method(owner, name), scope))]
    keep_earlier_method: (AbiMethod::Method(name, _, _), _, owner, scope) => scope;
    #[k::requires(!map::in_keys(Qualified::Method(owner, name), scope))]
    publish_abi_method: (AbiMethod::Method(name, parameters, result), abi, owner, scope) =>
        map::update(scope, Qualified::Method(owner, name), BoundName::Bound(
            BindingPlace::Function(Callee::Method(DeclId::UtxoAbiMethod(owner, abi, name)), ParameterTypes(parameters, 0)),
            Expected::Fixed(AbiMethodResult(result)), false));
}

#[k::function(partial)]
fn RegisterConstructorSignature(
    function: k::Term<ResourceFunction>, owner: k::Term<DeclarationId>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

#[k::function(total)]
fn RecordMemberSignatureIssue(
    name: k::Term<SourceIdentifier>, reason: k::Term<string::String>, registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

k::equations! {
    for RecordMemberSignatureIssue;
    keep_previous_registration: (name, reason, Callables::Registered(scope, names, issues)) =>
        Callables::Registered(scope, names, list::concat(issues, list::item(SignatureError::Rejected(IdentifierText(name), reason))));
}

#[k::function(total)]
fn RegisterMemberAnnotationIssue(
    name: k::Term<SourceIdentifier>, parameters: k::Term<CheckedParameters>,
    formals_resolved: k::Term<Bool>, result: k::Term<AnnotationResolution>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

k::equations! {
    for RegisterMemberAnnotationIssue;
    invalid_parameter_type: (name, ParameterCheck::Rejected(reason), false, _, registration) =>
        RecordMemberSignatureIssue(name, reason, registration);
    invalid_result_type: (name, _, true, ResolvedAnnotation::Rejected(reason), registration) =>
        RecordMemberSignatureIssue(name, reason, registration);
    #[k::equation(owise)]
    no_annotation_issue: (_, _, _, _, registration) => registration;
}

k::equations! {
    for RegisterConstructorSignature;
    #[k::requires(map::in_keys(IdentifierText(name), scope))]
    duplicate_constructor: (MemberFunction::Function(name, ParameterCheck::Ready(_, _), ResolvedAnnotation::Known(_), _),
        _, registration @ Callables::Registered(scope, _, _)) =>
        RecordMemberSignatureIssue(name, "function-already-defined", registration);
    #[k::requires(!map::in_keys(IdentifierText(name), scope))]
    callable_constructor: (MemberFunction::Function(name, parameters @ ParameterCheck::Ready(_, _), ResolvedAnnotation::Known(_), _),
        owner @ DeclId::Declared(_, DeclKind::Utxo(), _), Callables::Registered(scope, names, issues)) =>
        Callables::Registered(
            BindFunction(IdentifierText(name), Callee::Constructor(ResourceMemberId(owner, DeclKind::Constructor(), name)),
                AggregateType::Resource(owner), parameters, scope), names, issues);
    #[k::requires(!map::in_keys(IdentifierText(name), scope))]
    callable_mint: (MemberFunction::Function(name, parameters @ ParameterCheck::Ready(_, _), ResolvedAnnotation::Known(_), _),
        owner @ DeclId::Declared(_, DeclKind::Token(), _), Callables::Registered(scope, names, issues)) =>
        Callables::Registered(
            BindFunction(IdentifierText(name), Callee::TokenMint(ResourceMemberId(owner, DeclKind::TokenMint(), name)),
                AggregateType::ConcreteToken(owner), parameters, scope), names, issues);
    #[k::equation(owise)]
    deferred_constructor: (MemberFunction::Function(name, parameters, result, _), _, registration) =>
        RegisterMemberAnnotationIssue(name, parameters, FormalAnnotationsResolved(parameters), result, registration);
}

/// A public method excludes matches in every callable namespace of this UTXO.
#[k::function(total, internal)]
pub fn UniquePublicMethodNames(members: k::Term<UtxoMembers>) -> k::Term<Bool> {
    set::size(set::difference(set::from_list(PublicMethodNames(members)), NonPublicMemberNames(members))) ==
        list::size(PublicMethodNames(members))
}

#[k::function(total)]
fn PublicMethodNames(members: k::Term<UtxoMembers>) -> k::Term<List<string::String>>;

#[k::function(total)]
fn NonPublicMemberNames(members: k::Term<UtxoMembers>) -> k::Term<Set<string::String>>;

#[k::function(total)]
fn ImplementationNames(methods: k::Term<AbiImplementations>) -> k::Term<Set<string::String>>;

k::equations! {
    for PublicMethodNames;
    public_name_members: (UtxoMemberList::More(head, rest)) =>
        list::concat(PublicMethodNames(head), PublicMethodNames(rest));
    public_name_unit_method: (Member::UnitMethod(name, _)) => list::item(IdentifierText(name));
    public_name_value_method: (Member::Method(name, _, _)) => list::item(IdentifierText(name));
    public_name_parameterized_unit_method: (Member::UnitMethodWithParameters(name, _, _)) => list::item(IdentifierText(name));
    public_name_parameterized_value_method: (Member::MethodWithParameters(name, _, _, _)) => list::item(IdentifierText(name));
    #[k::equation(owise)]
    public_name_other_member: (_) => [];
}

k::equations! {
    for NonPublicMemberNames;
    non_public_name_members: (UtxoMemberList::More(head, rest)) =>
        set::union(NonPublicMemberNames(head), NonPublicMemberNames(rest));
    non_public_name_constructor: (Member::Constructor(_, function)) => ImplementationNames(function);
    non_public_name_abi_implementation: (Member::AbiImpl(_, methods)) => ImplementationNames(methods);
    #[k::equation(owise)]
    non_public_name_other_member: (_) => set::empty();
}

#[k::equation]
fn private_helper_name(
    helper: AbiImplementation,
    k::term![NonPublicMemberNames(helper)]: k::Term<Set>,
) -> k::Term<Set> {
    ImplementationNames(helper)
}

k::equations! {
    for ImplementationNames;
    implementation_name_methods: (ImplementationList::More(head, rest)) =>
        set::union(ImplementationNames(head), ImplementationNames(rest));
    implementation_name_unit_method: (Implementation::UnitBody(name, _)) => set::item(IdentifierText(name));
    implementation_name_parameterized_unit_method: (Implementation::UnitBodyWithParameters(name, _, _)) => set::item(IdentifierText(name));
    implementation_name_empty_unit_method: (Implementation::EmptyBody(name)) => set::item(IdentifierText(name));
    implementation_name_empty_parameterized_unit_method: (Implementation::EmptyBodyWithParameters(name, _)) => set::item(IdentifierText(name));
    implementation_name_value_method: (Implementation::ValueBody(name, _, _)) => set::item(IdentifierText(name));
    implementation_name_parameterized_value_method: (Implementation::ValueBodyWithParameters(name, _, _, _)) => set::item(IdentifierText(name));
    implementation_name_empty_value_method: (Implementation::EmptyValueBody(name, _)) => set::item(IdentifierText(name));
    implementation_name_empty_parameterized_value_method: (Implementation::EmptyValueBodyWithParameters(name, _, _)) => set::item(IdentifierText(name));
}

#[k::function(partial, internal)]
pub fn RegisterEvents(
    signatures: k::Term<AbiSignatures>,
    module: k::Term<string::String>,
    abi: k::Term<string::String>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial, internal)]
pub fn BindEvent(
    name: k::Term<SourceIdentifier>,
    module: k::Term<string::String>,
    abi: k::Term<string::String>,
    parameters: k::Term<CheckedParameters>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for RegisterEvents;
    remaining_signatures: (SignatureList::More(head, rest), module, abi, bindings) =>
        RegisterEvents(rest, module, abi, RegisterEvents(head, module, abi, bindings));
    event_signature: (Signature::Event(name, params), module, abi, bindings) =>
        BindEvent(name, module, abi, CheckParameters(params, ParameterCheck::Ready([], map::empty())), bindings);
    parameterless_event_signature: (Signature::EventWithoutParameters(name), module, abi, bindings) =>
        BindEvent(name, module, abi, ParameterCheck::Ready([], map::empty()), bindings);
    public_event_signature: (Signature::EventWithPublicParameters(name, params), module, abi, bindings) =>
        BindEvent(name, module, abi, CheckResourceParameters(params, map::empty(), ParameterCheck::Ready([], map::empty())), bindings);
    #[k::equation(owise)]
    non_event_signature: (_, _, _, bindings) => bindings;
}

k::equations! {
    for BindEvent;
    registered: (name, module, abi, ParameterCheck::Ready(params, _), bindings) =>
        map::update(bindings, Qualified::Event(IdentifierText(name)), BoundName::Bound(BindingPlace::Event(
            DeclId::AbiEvent(module, abi, IdentifierText(name)), ParameterTypes(params, 0)),
            Expected::Fixed(AggregateType::Unit()), false));
    #[k::equation(owise)]
    unsupported_event: (_, _, _, _, bindings) => bindings;
}

#[k::function(partial, internal)]
pub fn EventDefinitions(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
) -> k::Term<List<TypedDefinition>>;

#[k::function(partial, internal)]
pub fn AbiEventDefinitions(
    signatures: k::Term<AbiSignatures>,
    module: k::Term<string::String>,
    abi: k::Term<string::String>,
) -> k::Term<List<TypedDefinition>>;

#[k::function(total, internal)]
pub fn CheckedEventDefinition(
    declaration: k::Term<DeclarationId>,
    params: k::Term<CheckedParameters>,
) -> k::Term<List<TypedDefinition>>;

k::equations! {
    for EventDefinitions;
    event_definitions_remaining_declarations: (SourceDeclarations::More(head, rest), module) =>
        list::concat(EventDefinitions(head, module), EventDefinitions(rest, module));
    event_definitions_abi_events: (AbiDeclaration::Declare(name, signatures), module) =>
        AbiEventDefinitions(signatures, module, IdentifierText(name));
    #[k::equation(owise)]
    no_events: (_, _) => [];
}

k::equations! {
    for AbiEventDefinitions;
    abi_event_definitions_remaining_signatures: (SignatureList::More(head, rest), module, abi) =>
        list::concat(AbiEventDefinitions(head, module, abi), AbiEventDefinitions(rest, module, abi));
    abi_event_definitions_event_signature: (Signature::Event(name, params), module, abi) =>
        CheckedEventDefinition(DeclId::AbiEvent(module, abi, IdentifierText(name)),
            CheckParameters(params, ParameterCheck::Ready([], map::empty())));
    parameterless_event_definition: (Signature::EventWithoutParameters(name), module, abi) =>
        CheckedEventDefinition(DeclId::AbiEvent(module, abi, IdentifierText(name)),
            ParameterCheck::Ready([], map::empty()));
    public_event_definition: (Signature::EventWithPublicParameters(name, params), module, abi) =>
        CheckedEventDefinition(DeclId::AbiEvent(module, abi, IdentifierText(name)),
            CheckResourceParameters(params, map::empty(), ParameterCheck::Ready([], map::empty())));
    #[k::equation(owise)]
    no_event: (_, _, _) => [];
}

k::equations! {
    for CheckedEventDefinition;
    checked_event: (declaration, ParameterCheck::Ready(parameters, _)) =>
        list::item(Definition::Event(declaration, parameters));
    #[k::equation(owise)]
    invalid_event: (_, _) => [];
}
