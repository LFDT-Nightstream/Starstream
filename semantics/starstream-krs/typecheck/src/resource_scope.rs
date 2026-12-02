//! Register concrete resource identities, callable methods, and event signatures.

use crate::annotations::{Annotated, AnnotationResolution, ResolvedAnnotation, ScopedAnnotation};
use crate::calls::{BindFunction, BindZeroArgumentFunction};
use crate::names::IdentifierText;
use crate::parameters::{
    CheckParameters, CheckResourceParameters, CheckedParameters, ParameterCheck, ParameterTypes,
};
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Qualified};
use crate::types::Expected;
use crate::token::TokenCallables;
use k::builtin::{Bool, List, Map, Set, list, map, set, string};
use starstream_syntax::abi::{
    AbiDeclaration, AbiImplementation, AbiImplementations, AbiSignatures, Implementation, ImplementationList,
    Signature, SignatureList,
};
use starstream_syntax::utxo::{Member, Utxo, UtxoMemberList, UtxoMembers};
use starstream_syntax::token::Token;
use starstream_syntax::{BracedBlock, BracedBlockSyntax, SourceDeclarations, SourceIdentifier, SourceProgram};
use starstream_typed_ast::call::{Callee, DeclId, DeclKind, DeclarationId};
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

#[k::function(total, internal)]
pub fn ResourceNames(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(total, internal)]
pub fn DeclareResourceType(
    name: k::Term<SourceIdentifier>,
    module: k::Term<string::String>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>> {
    map::update(
        bindings,
        Qualified::Type(IdentifierText(name)),
        BoundName::Bound(
            BindingPlace::Type(),
            Expected::Fixed(AggregateType::Resource(DeclId::Declared(
                module,
                DeclKind::Utxo(),
                IdentifierText(name),
            ))),
            false,
        ),
    )
}

k::equations! {
    for ResourceNames;
    remaining_declarations: (SourceDeclarations::More(head, rest), module, bindings) =>
        ResourceNames(rest, module, ResourceNames(head, module, bindings));
    utxo_resource: (Utxo::Declaration(name, _), module, bindings) => DeclareResourceType(name, module, bindings);
    empty_utxo_resource: (Utxo::EmptyUtxo(name), module, bindings) => DeclareResourceType(name, module, bindings);
    concrete_token_type: (Token::Token(_, name, _), module, bindings) => map::update(bindings,
        Qualified::Type(IdentifierText(name)), BoundName::Bound(BindingPlace::Type(),
            Expected::Fixed(AggregateType::ConcreteToken(DeclId::Declared(module, DeclKind::Token(), IdentifierText(name)))), false));
    #[k::equation(owise)]
    non_resource: (_, _, bindings) => bindings;
}

#[k::function(partial, internal)]
pub fn ResourceCallables(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial, internal)]
pub fn ResourceMembers(
    members: k::Term<UtxoMembers>,
    owner: k::Term<DeclarationId>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial, internal)]
pub fn ResourceAbiMethods(
    methods: k::Term<AbiImplementations>,
    owner: k::Term<DeclarationId>,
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
    for ResourceCallables;
    resource_callables_remaining_declarations: (SourceDeclarations::More(head, rest), module, bindings) =>
        ResourceCallables(rest, module, ResourceCallables(head, module, bindings));
    resource_callables_utxo: (Utxo::Declaration(name, members), module, bindings) =>
        ResourceMembers(members, DeclId::Declared(module, DeclKind::Utxo(), IdentifierText(name)), bindings);
    source_token_callables: (Token::Token(_, name, parts), module, bindings) =>
        TokenCallables(parts, DeclId::Declared(module, DeclKind::Token(), IdentifierText(name)), bindings);
    abi_events: (AbiDeclaration::Declare(name, signatures), module, bindings) =>
        RegisterEvents(signatures, module, IdentifierText(name), bindings);
    #[k::equation(owise)]
    resource_callables_non_resource: (_, _, bindings) => bindings;
}

k::equations! {
    for ResourceMembers;
    remaining_members: (UtxoMemberList::More(head, rest), owner, bindings) =>
        ResourceMembers(rest, owner, ResourceMembers(head, owner, bindings));
    zero_argument_constructor: (Member::Constructor(_, name, _), owner, bindings) =>
        BindZeroArgumentFunction(Qualified::Constructor(owner, IdentifierText(name)), Callee::Constructor(ResourceMemberId(owner, DeclKind::Constructor(), name)),
            AggregateType::Resource(owner), bindings);
    parameterized_constructor: (Member::ConstructorWithParameters(_, name, params, _), owner, bindings) =>
        BindFunction(Qualified::Constructor(owner, IdentifierText(name)), Callee::Constructor(ResourceMemberId(owner, DeclKind::Constructor(), name)),
            AggregateType::Resource(owner), CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), bindings);
    public_constructor_parameters: (Member::ConstructorWithPublicParameters(_, name, params, _), owner, bindings) =>
        BindFunction(Qualified::Constructor(owner, IdentifierText(name)), Callee::Constructor(ResourceMemberId(owner, DeclKind::Constructor(), name)),
            AggregateType::Resource(owner), CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), bindings);
    unit_method: (Member::UnitMethod(name, _), owner, bindings) =>
        BindZeroArgumentFunction(Qualified::Method(owner, IdentifierText(name)), Callee::Method(ResourceMemberId(owner, DeclKind::Method(), name)),
            AggregateType::Unit(), bindings);
    value_method: (Member::Method(name, result, _), owner, bindings) =>
        BindZeroArgumentFunction(Qualified::Method(owner, IdentifierText(name)), Callee::Method(ResourceMemberId(owner, DeclKind::Method(), name)),
            Annotated(result), bindings);
    parameterized_unit_method: (Member::UnitMethodWithParameters(name, params, _), owner, bindings) =>
        BindFunction(Qualified::Method(owner, IdentifierText(name)), Callee::Method(ResourceMemberId(owner, DeclKind::Method(), name)),
            AggregateType::Unit(), CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), bindings);
    parameterized_value_method: (Member::MethodWithParameters(name, params, result, _), owner, bindings) =>
        BindFunction(Qualified::Method(owner, IdentifierText(name)), Callee::Method(ResourceMemberId(owner, DeclKind::Method(), name)),
            Annotated(result), CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), bindings);
    abi_implementation: (Member::AbiImpl(_, methods), owner, bindings) => ResourceAbiMethods(methods, owner, bindings);
    #[k::equation(owise)]
    other_member: (_, _, bindings) => bindings;
}

k::equations! {
    for ResourceAbiMethods;
    remaining_methods: (ImplementationList::More(head, rest), owner, bindings) =>
        ResourceAbiMethods(rest, owner, ResourceAbiMethods(head, owner, bindings));
}

#[k::equation]
fn last_resource_abi_method(
    method: AbiImplementation, owner: DeclarationId, bindings: Map,
    k::term![ResourceAbiMethods(method, owner, bindings)]: k::Term<Map>,
) -> k::Term<Map> {
    BindResourceAbiMethod(ReadResourceFunction(method, bindings), owner, bindings)
}

#[k::function(partial)]
fn BindResourceAbiMethod(
    method: k::Term<ResourceFunction>, owner: k::Term<DeclarationId>, bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for BindResourceAbiMethod;
    checked_result: (MemberFunction::Function(name, parameters, ResolvedAnnotation::Known(result), _), owner, bindings) =>
        BindFunction(Qualified::Method(owner, IdentifierText(name)), Callee::Method(ResourceMemberId(owner, DeclKind::Method(), name)),
            result, parameters, bindings);
    #[k::equation(owise)]
    unresolved_result: (_, _, bindings) => bindings;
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
    non_public_name_constructor: (Member::Constructor(_, name, _)) => set::item(IdentifierText(name));
    non_public_name_parameterized_constructor: (Member::ConstructorWithParameters(_, name, _, _)) => set::item(IdentifierText(name));
    non_public_name_public_parameter_constructor: (Member::ConstructorWithPublicParameters(_, name, _, _)) => set::item(IdentifierText(name));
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
