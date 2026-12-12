//! Resolve nested qualified values from the same namespaces used for imports.

use crate::invoke::{
    FindBinding, FindCallName, HasBinding, PlanCallArguments, PlanNamedCall,
    ResourceConstructorNamespace,
};
use crate::names::IdentifierText;
use crate::plan::{
    Binding, BindingName, BindingPlace, BoundName, Pending, Place, Plan, PlanRuntimeCall,
    PlanRuntimeInvocation, PlanScriptCall, Qualified, Read, ValueScope,
};
use crate::types::{Expected, TypeRef};
use crate::variants::{PlanUnitVariant, Selected, VariantOfType, VariantSelection};
use k::builtin::{Bool, Int, List, Map, list, string};
use starstream_syntax::{Arguments, Scope, ScopedName, SourceIdentifier};
use starstream_typed_ast::aggregate::Payload;
use starstream_typed_ast::call::DeclarationId;
use starstream_typed_ast::value_type::{
    AggregateType, EnumRepresentation, Members, ValueType, ValueTypes,
};

#[k::function(partial, internal)]
pub fn OwnsNamespace(
    name: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool> {
    OwnsTypeOrExplicitNamespace(HasBinding(scope, Qualified::Namespace(name)), name, scope)
}

#[k::function(partial)]
fn OwnsTypeOrExplicitNamespace(
    has_namespace: k::Term<Bool>,
    name: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool>;

k::equations! {
    for OwnsTypeOrExplicitNamespace;
    explicit_namespace_bound: (true, _, _) => true;
    check_type_namespace: (false, name, scope) =>
        OccupiesTypeNamespace(FindBinding(scope, Qualified::Type(name)), scope);
}

#[k::function(partial, internal)]
pub fn OccupiesTypeNamespace(
    binding: k::Term<Binding>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool>;

k::equations! {
    for OccupiesTypeNamespace;
    prelude_option_namespace: (BoundName::PreludeOption(), _) => true;
    prelude_result_namespace: (BoundName::PreludeResult(), _) => true;
    resource_constructor_namespace: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::Resource(owner)), _), scope) =>
        HasBinding(scope, Qualified::ConstructorNamespace(owner));
    token_constructor_namespace: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::ConcreteToken(owner)), _), scope) =>
        HasBinding(scope, Qualified::ConstructorNamespace(owner));
    enum_constructor_namespace: (BoundName::Bound(BindingPlace::EnumDeclaration(owner), _, _), scope) =>
        HasBinding(scope, Qualified::ConstructorNamespace(owner));
    #[k::equation(owise)]
    current_enum_namespace: (binding, _) => IsEnumType(binding);
}

#[k::function(total, internal)]
pub fn IsEnumType(binding: k::Term<Binding>) -> k::Term<Bool>;

k::equations! {
    for IsEnumType;
    declared_enum_type: (BoundName::Bound(BindingPlace::EnumDeclaration(_), _, _)) => true;
    #[k::equation(owise)]
    no_enum_namespace: (_) => false;
}

k::sorts! { QualifiedLookup; }

#[k::constructors(sort = QualifiedLookup, result = k::KResult, internal)]
pub enum Lookup {
    #[k::syntax("#qualifiedCallable({binding})")]
    Callable { binding: Binding },
    #[k::syntax("#qualifiedVariant({variant})")]
    Variant { variant: VariantSelection },
    #[k::syntax("#missingQualifiedNamespace({name})")]
    MissingNamespace { name: string::String },
}

#[k::function(partial, internal)]
pub fn ResolveQualifiedMember(
    path: k::Term<ScopedName>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<QualifiedLookup>;

#[k::equation]
fn resolve_final_name(
    name: SourceIdentifier,
    scope: Map,
    k::term![ResolveQualifiedMember(name, scope)]: k::Term<QualifiedLookup>,
) -> k::Term<QualifiedLookup> {
    Lookup::Callable(FindCallName(name, scope))
}

k::equations! {
    for ResolveQualifiedMember;
    resolve_qualified_part: (Scope::Qualified(prefix, rest), scope) =>
        ResolveQualifiedNamespace(IdentifierText(prefix), rest, scope);
}

#[k::function(total, internal)]
pub fn QualifiedKeywordBinding(target: k::Term<QualifiedLookup>) -> k::Term<Binding>;

k::equations! {
    for QualifiedKeywordBinding;
    qualified_keyword_binding: (Lookup::Callable(binding)) => binding;
    missing_keyword_namespace: (Lookup::MissingNamespace(_)) => BoundName::MissingNamespace();
    enum_unit_value: (Lookup::Variant(Selected::Known(index, payload @ Payload::Unit(), ty))) =>
        BoundName::Bound(BindingPlace::Variant(index, payload), ty, false);
    enum_tuple_function: (Lookup::Variant(Selected::Known(index, payload @ Payload::Tuple(_), ty))) =>
        BoundName::Bound(BindingPlace::Variant(index, payload), ty, false);
    #[k::equation(owise)]
    missing_enum_value: (Lookup::Variant(_)) => BoundName::Missing();
}

#[k::function(partial, internal)]
pub fn ResolveQualifiedNamespace(
    prefix: k::Term<string::String>,
    rest: k::Term<ScopedName>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<QualifiedLookup> {
    ResolveNamespaceBinding(
        FindBinding(scope, Qualified::Namespace(prefix)),
        EnumVariantBinding(FindBinding(scope, Qualified::Type(prefix)), scope),
        prefix,
        rest,
        scope,
    )
}

#[k::function(partial, internal)]
pub fn EnumVariantBinding(
    binding: k::Term<Binding>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Binding>;

k::equations! {
    for EnumVariantBinding;
    declared_enum_namespace: (BoundName::Bound(BindingPlace::EnumDeclaration(owner), _, _), scope) =>
        ResourceConstructorNamespace(owner, scope);
    #[k::equation(owise)]
    other_namespace_binding: (binding, _) => binding;
}

#[k::function(partial, internal)]
pub fn ResolveNamespaceBinding(
    namespace: k::Term<Binding>,
    ty: k::Term<Binding>,
    prefix: k::Term<string::String>,
    rest: k::Term<ScopedName>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<QualifiedLookup>;

#[k::equation]
fn resolve_declared_enum_variant_member(
    owner: DeclarationId,
    source_owner: DeclarationId,
    layout: ValueType,
    variants: List,
    prefix: string::String,
    member: SourceIdentifier,
    scope: Map,
    k::term![ResolveNamespaceBinding(
        BoundName::Missing(),
        BoundName::Bound(
            BindingPlace::EnumDeclaration(owner),
            Expected::DeclaredEnum(source_owner, layout, variants),
            false
        ),
        prefix,
        member,
        scope
    )]: k::Term<QualifiedLookup>,
) -> k::Term<QualifiedLookup> {
    Lookup::Variant(VariantOfType(
        BoundName::Bound(
            BindingPlace::EnumDeclaration(owner),
            Expected::DeclaredEnum(source_owner, layout, variants),
            false,
        ),
        IdentifierText(member),
    ))
}

#[k::equation]
fn resolve_qualified_utxo_constructor(
    owner: DeclarationId,
    prefix: string::String,
    member: SourceIdentifier,
    scope: Map,
    k::term![ResolveNamespaceBinding(
        BoundName::Missing(),
        BoundName::Bound(
            BindingPlace::Type(),
            Expected::Fixed(AggregateType::Resource(owner)),
            false
        ),
        prefix,
        member,
        scope
    )]: k::Term<QualifiedLookup>,
) -> k::Term<QualifiedLookup> {
    ResolveNamespaceBinding(
        ResourceConstructorNamespace(owner, scope),
        BoundName::Missing(),
        prefix,
        member,
        scope,
    )
}

#[k::equation]
fn resolve_qualified_token_mint(
    owner: DeclarationId,
    prefix: string::String,
    member: SourceIdentifier,
    scope: Map,
    k::term![ResolveNamespaceBinding(
        BoundName::Missing(),
        BoundName::Bound(
            BindingPlace::Type(),
            Expected::Fixed(AggregateType::ConcreteToken(owner)),
            false
        ),
        prefix,
        member,
        scope
    )]: k::Term<QualifiedLookup>,
) -> k::Term<QualifiedLookup> {
    ResolveNamespaceBinding(
        ResourceConstructorNamespace(owner, scope),
        BoundName::Missing(),
        prefix,
        member,
        scope,
    )
}

k::equations! {
    for ResolveNamespaceBinding;
    resolve_child_namespace: (BoundName::Namespace(exports), _, _, rest, _) => ResolveQualifiedMember(rest, exports);
    declared_enum_has_no_child_namespace: (BoundName::Missing(),
        BoundName::Bound(_, Expected::DeclaredEnum(_, _, _), false), _, Scope::Qualified(child, _), _) =>
        Lookup::MissingNamespace(IdentifierText(child));
    #[k::equation(owise)]
    missing_namespace_binding: (_, _, prefix, _, _) => Lookup::MissingNamespace(prefix);
}

#[k::function(total, internal)]
pub fn PlanQualifiedValue(
    target: k::Term<QualifiedLookup>,
    expected: k::Term<TypeRef>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanQualifiedValue;
    read_qualified_binding: (Lookup::Callable(binding), expected, _) => Read(binding, expected);
    qualified_variant_value: (Lookup::Variant(variant), expected, site) => PlanUnitVariant(variant, expected, site);
    missing_namespace_for_value: (Lookup::MissingNamespace(name), _, _) => Pending::UnknownNamespace(name);
}

#[k::function(partial, internal)]
pub fn PlanQualifiedCall(
    target: k::Term<QualifiedLookup>,
    args: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanQualifiedCallWithoutArguments(
    target: k::Term<QualifiedLookup>,
    expected: k::Term<TypeRef>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(total, internal)]
pub fn PlanQualifiedRuntime(
    target: k::Term<QualifiedLookup>,
    expected: k::Term<TypeRef>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanQualifiedRuntimeWithArguments(
    target: k::Term<QualifiedLookup>,
    args: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanQualifiedRuntime;
    qualified_runtime_target: (Lookup::Callable(binding), expected) => PlanRuntimeCall(binding, expected);
    missing_namespace_for_runtime: (Lookup::MissingNamespace(_), _) => Pending::Error("unknown-namespace");
    runtime_variant_target: (Lookup::Variant(_), _) => Pending::Error("runtime-not-required");
}

k::equations! {
    for PlanQualifiedRuntimeWithArguments;
    qualified_runtime_invocation: (Lookup::Callable(binding), args, expected, scope, site) =>
        PlanRuntimeInvocation(binding, args, expected, scope, site);
    missing_namespace_for_runtime_invocation: (Lookup::MissingNamespace(_), _, _, _, _) => Pending::Error("unknown-namespace");
    runtime_variant_invocation: (Lookup::Variant(_), _, _, _, _) => Pending::Error("runtime-not-required");
}

#[k::function(total, internal)]
pub fn VariantParameterTypes(members: k::Term<ValueTypes>) -> k::Term<List<ValueType>>;

k::equations! {
    for PlanQualifiedCall;
    qualified_function: (Lookup::Callable(binding), args, expected, scope, site) =>
        PlanNamedCall(binding, args, expected, scope, site);
    qualified_tuple_variant: (Lookup::Variant(Selected::Known(index, Payload::Tuple(members), ty)), args, expected, scope, site) =>
        Pending::Variant(index, PlanCallArguments(args, VariantParameterTypes(members), scope, site), ty, expected, "call-argument-type");
    qualified_called_unit_variant: (Lookup::Variant(Selected::Known(_, Payload::Unit(), _)), _, _, _, _) => Pending::Error("not-callable");
    missing_namespace_for_call: (Lookup::MissingNamespace(name), _, _, _, _) => Pending::UnknownNamespace(name);
    #[k::equation(owise)]
    invalid_qualified_call: (_, _, _, _, _) => Pending::Error("unbound-name");
}

k::equations! {
    for PlanQualifiedCallWithoutArguments;
    qualified_zero_argument_function: (Lookup::Callable(binding), expected, site) => PlanScriptCall(binding, expected, site);
    qualified_empty_tuple_variant: (Lookup::Variant(Selected::Known(index, Payload::Tuple(Members::End()), ty)), expected, _) =>
        Pending::Variant(index, [], ty, expected, "call-argument-type");
    qualified_nonempty_tuple_variant: (Lookup::Variant(Selected::Known(_, Payload::Tuple(Members::More(_, _)), _)), _, _) =>
        Pending::Error("call-argument-count");
    qualified_nullary_unit_variant: (Lookup::Variant(Selected::Known(_, Payload::Unit(), _)), _, _) => Pending::Error("not-callable");
    missing_namespace_for_zero_argument_call: (Lookup::MissingNamespace(name), _, _) => Pending::UnknownNamespace(name);
    #[k::equation(owise)]
    invalid_qualified_zero_argument_call: (_, _, _) => Pending::Error("unbound-name");
}

k::equations! {
    for VariantParameterTypes;
    variant_parameter: (Members::More(ty, rest)) =>
        list::concat(list::item(ty), VariantParameterTypes(rest));
    no_more_variant_parameters: (Members::End()) => [];
}
