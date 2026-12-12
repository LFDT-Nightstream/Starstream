//! Resolve the callable names visible to a module's bodies.

#[cfg(typecheck_mode = "graph")]
use crate::abi_constants::{AbiConstant, AbiConstantBindings};
use crate::annotations::{
    AnnotationResolution, ResolvedAnnotation, ScopedAnnotation, ScopedFormalAnnotation,
    ScopedKnownTypeReference,
};
#[cfg(typecheck_mode = "graph")]
use crate::invoke::FindBinding;
use crate::names::IdentifierText;
use crate::parameters::{
    CheckResourceParameters, CheckScopedParameters, CheckedParameters, ParameterCheck,
    ParameterTypes,
};
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Qualified};
use crate::types::{Expected, TypeRef};
#[cfg(typecheck_mode = "graph")]
use k::builtin::kequal;
use k::builtin::{Bool, List, Map, list, map, set, string};
use starstream_syntax::abi::{AbiDeclaration, AbiSignatures, Signature, SignatureList};
use starstream_syntax::{
    Declaration, SourceDeclarations, SourceIdentifier, SourceProgram, TypeAnnotation,
};
#[cfg(typecheck_mode = "graph")]
use starstream_syntax::{aggregate::Aggregate, token::Token, utxo::Utxo};
#[cfg(typecheck_mode = "graph")]
use starstream_typed_ast::call::DeclarationKind;
use starstream_typed_ast::call::{CallTarget, Callee, DeclId, DeclKind, DeclarationId};
use starstream_typed_ast::value_type::{AggregateType, ValueType};

#[k::function(total, internal)]
pub fn PreludeTypeBindings() -> k::Term<Map<BindingName, Binding>> {
    map::update(
        map::update(
            map::empty(),
            crate::plan::Qualified::Type("Option"),
            BoundName::PreludeOption(),
        ),
        crate::plan::Qualified::Type("Result"),
        BoundName::PreludeResult(),
    )
}

#[cfg(typecheck_mode = "graph")]
#[k::function(partial, internal)]
pub fn ReserveLocalAbiConstants(
    source: k::Term<SourceProgram>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[cfg(typecheck_mode = "graph")]
k::equations! {
    for ReserveLocalAbiConstants;
    next_declaration: (SourceDeclarations::More(head, rest), scope) =>
        ReserveLocalAbiConstants(rest, ReserveLocalAbiConstants(head, scope));
    reserve_abi_constants: (AbiDeclaration::Declare(_, signatures), scope) =>
        ReserveConstantNames(AbiConstantNames(signatures), scope);
    #[k::equation(owise)]
    no_abi_constants: (_, scope) => scope;
}

#[cfg(typecheck_mode = "graph")]
#[k::function(partial)]
fn ReserveConstantNames(
    names: k::Term<List<string::String>>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[cfg(typecheck_mode = "graph")]
k::equations! {
    for ReserveConstantNames;
    reserve_constant: ([name, rest @ ..], scope) =>
        ReserveConstantNames(rest, map::update(scope, name, BoundName::Missing()));
    no_more_constant_names: ([], scope) => scope;
}

#[cfg(typecheck_mode = "graph")]
#[k::function(partial, internal)]
pub fn ModuleExports(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
    separate_artifact: k::Term<Bool>,
    scope: k::Term<Map<BindingName, Binding>>,
    names: k::Term<List<string::String>>,
    constants: k::Term<List<AbiConstant>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>> {
    ExportCallableNames(
        names,
        module,
        separate_artifact,
        scope,
        map::update_all(
            ExportAbiDeclarations(
                source,
                module,
                scope,
                ExportLocalMembers(
                    source,
                    module,
                    scope,
                    AbiConstantBindings(constants, module, map::empty()),
                ),
            ),
            nominal,
        ),
    )
}

#[cfg(typecheck_mode = "graph")]
#[k::function(partial)]
fn ExportLocalMembers(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
    exports: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[cfg(typecheck_mode = "graph")]
k::equations! {
    for ExportLocalMembers;
    next_local_export_declaration: (SourceDeclarations::More(head, rest), module, scope, exports) =>
        ExportLocalMembers(rest, module, scope, ExportLocalMembers(head, module, scope, exports));
    utxo_declaration: (Utxo::Declaration(name, _), module, scope, exports) =>
        ExportLocalResource(IdentifierText(name), DeclKind::Utxo(), module, scope, exports);
    empty_utxo_declaration: (Utxo::EmptyUtxo(name), module, scope, exports) =>
        ExportLocalResource(IdentifierText(name), DeclKind::Utxo(), module, scope, exports);
    token_declaration: (Token::Token(_, name, _), module, scope, exports) =>
        ExportLocalResource(IdentifierText(name), DeclKind::Token(), module, scope, exports);
    enum_declaration: (Aggregate::Enum(name, _), module, scope, exports) =>
        ExportLocalConstructorNamespace(DeclId::Declared(module, DeclKind::Enum(), IdentifierText(name)), scope, exports);
    empty_enum_declaration: (Aggregate::EmptyEnum(name), module, scope, exports) =>
        ExportLocalConstructorNamespace(DeclId::Declared(module, DeclKind::Enum(), IdentifierText(name)), scope, exports);
    #[k::equation(owise)]
    other_local_export_declaration: (_, _, _, exports) => exports;
}

#[cfg(typecheck_mode = "graph")]
#[k::function(partial)]
fn ExportLocalResource(
    name: k::Term<string::String>,
    kind: k::Term<DeclarationKind>,
    module: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
    exports: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>> {
    let owner = DeclId::Declared(module, kind, name);
    let key = Qualified::Type(name);
    ExportLocalConstructorNamespace(
        owner,
        scope,
        ExportLocalResourceType(owner, key, FindBinding(scope, key), exports),
    )
}

#[cfg(typecheck_mode = "graph")]
#[k::function(total)]
fn ExportLocalResourceType(
    owner: k::Term<DeclarationId>,
    key: k::Term<BindingName>,
    binding: k::Term<Binding>,
    exports: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[cfg(typecheck_mode = "graph")]
k::equations! {
    for ExportLocalResourceType;
    #[k::requires(kequal::eq(candidate, owner))]
    local_utxo: (owner, key, binding @ BoundName::Bound(BindingPlace::Type(),
        Expected::Fixed(AggregateType::Resource(candidate)), _), exports) =>
        map::update(exports, key, binding);
    #[k::requires(kequal::eq(candidate, owner))]
    local_token: (owner, key, binding @ BoundName::Bound(BindingPlace::Type(),
        Expected::Fixed(AggregateType::ConcreteToken(candidate)), _), exports) =>
        map::update(exports, key, binding);
    #[k::equation(owise)]
    other_resource_type: (_, _, _, exports) => exports;
}

#[cfg(typecheck_mode = "graph")]
#[k::function(partial)]
fn ExportLocalConstructorNamespace(
    owner: k::Term<DeclarationId>,
    scope: k::Term<Map<BindingName, Binding>>,
    exports: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>> {
    if map::in_keys(Qualified::ConstructorNamespace(owner), scope) {
        let key = Qualified::ConstructorNamespace(owner);
        map::update(exports, key, map::get(scope, key))
    } else {
        exports
    }
}

#[cfg(typecheck_mode = "graph")]
#[k::function(partial)]
fn ExportAbiDeclarations(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
    exports: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[cfg(typecheck_mode = "graph")]
k::equations! {
    for ExportAbiDeclarations;
    local_abi_names: (SourceDeclarations::More(head, rest), module, scope, exports) =>
        ExportAbiDeclarations(rest, module, scope, ExportAbiDeclarations(head, module, scope, exports));
    checked_local_abi: (AbiDeclaration::Declare(name, _), module, scope, exports) =>
        ExportAbiBinding(IdentifierText(name), module, FindBinding(scope, Qualified::Abi(IdentifierText(name))), exports);
    checked_empty_local_abi: (AbiDeclaration::EmptyAbi(name), module, scope, exports) =>
        ExportAbiBinding(IdentifierText(name), module, FindBinding(scope, Qualified::Abi(IdentifierText(name))), exports);
    #[k::equation(owise)]
    non_abi_name: (_, _, _, exports) => exports;
}

#[cfg(typecheck_mode = "graph")]
#[k::function(total)]
fn ExportAbiBinding(
    name: k::Term<string::String>,
    module: k::Term<string::String>,
    binding: k::Term<Binding>,
    exports: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[cfg(typecheck_mode = "graph")]
k::equations! {
    for ExportAbiBinding;
    #[k::requires(string::eq(module, owner))]
    owned_abi_export: (name, module, binding @ BoundName::Bound(BindingPlace::AbiDeclaration(_),
        Expected::Fixed(AggregateType::Abi(DeclId::Declared(owner, DeclKind::Abi(), _))), _), exports) =>
        map::update(exports, Qualified::Abi(name), binding);
    #[k::equation(owise)]
    no_local_abi_export: (_, _, _, exports) => exports;
}

#[cfg(typecheck_mode = "graph")]
#[k::function(partial, internal)]
pub fn ExportCallableNames(
    names: k::Term<List<string::String>>,
    module: k::Term<string::String>,
    external: k::Term<Bool>,
    scope: k::Term<Map<BindingName, Binding>>,
    exports: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[cfg(typecheck_mode = "graph")]
k::equations! {
    for ExportCallableNames;
    next_callable_export: ([name, rest @ ..], module, external, scope, exports) =>
        ExportCallableNames(rest, module, external, scope, ExportCallable(name, module, external, FindBinding(scope, name), exports));
    all_local_exports: ([], _, _, _, exports) => exports;
}

#[cfg(typecheck_mode = "graph")]
#[k::function(partial, internal)]
pub fn ExportCallable(
    name: k::Term<string::String>,
    module: k::Term<string::String>,
    external: k::Term<Bool>,
    binding: k::Term<Binding>,
    exports: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[cfg(typecheck_mode = "graph")]
k::equations! {
    for ExportCallable;
    #[k::requires(string::eq(owner, module))]
    local_helper_export: (name, module, false, binding @ BoundName::Bound(BindingPlace::Function(Callee::Local(DeclId::Declared(owner, DeclKind::Helper(), _)), _), _, _), exports) =>
        map::update(exports, name, binding);
    #[k::requires(string::eq(owner, module))]
    coordinator_export: (name, module, external, BoundName::Bound(BindingPlace::Function(
        Callee::Local(declaration @ DeclId::Declared(owner, DeclKind::Coordinator(), _)), parameters), result, false), exports) =>
        map::update(exports, name, BoundName::Bound(BindingPlace::Function(CoordinatorTarget(declaration, external), parameters), result, false));
    #[k::equation(owise)]
    skip_nonlocal_callable: (_, _, _, _, exports) => exports;
}

#[k::function(total, internal)]
pub fn ScriptTarget(
    module: k::Term<string::String>,
    name: k::Term<SourceIdentifier>,
    external: k::Term<Bool>,
) -> k::Term<CallTarget> {
    CoordinatorTarget(
        DeclId::Declared(module, DeclKind::Coordinator(), IdentifierText(name)),
        external,
    )
}

#[k::function(total)]
fn CoordinatorTarget(
    declaration: k::Term<DeclarationId>,
    external: k::Term<Bool>,
) -> k::Term<CallTarget> {
    if external {
        Callee::Coordinator(declaration)
    } else {
        Callee::Local(declaration)
    }
}

#[cfg(not(typecheck_mode = "graph"))]
#[k::function(total, internal)]
pub fn UniqueFunctionNames(source: k::Term<SourceProgram>) -> k::Term<Bool> {
    set::size(set::from_list(FunctionNames(source))) == list::size(FunctionNames(source))
}

#[cfg(not(typecheck_mode = "graph"))]
#[k::function(total, internal)]
pub fn FunctionNames(source: k::Term<SourceProgram>) -> k::Term<List<string::String>>;

#[k::function(total, internal)]
pub fn AbiConstantNames(signatures: k::Term<AbiSignatures>) -> k::Term<List<string::String>>;

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for FunctionNames;
    declaration_names: (SourceDeclarations::More(head, rest)) => list::concat(FunctionNames(head), FunctionNames(rest));
    public_parameter_script_name: (Declaration::ScriptWithPublicParameters(name, _, _, _)) => list::item(IdentifierText(name));
    public_parameter_unit_script_name: (Declaration::UnitScriptWithPublicParameters(name, _, _)) => list::item(IdentifierText(name));
    public_parameter_helper_name: (Declaration::FunctionWithPublicParameters(name, _, _, _)) => list::item(IdentifierText(name));
    public_parameter_unit_helper_name: (Declaration::UnitFunctionWithPublicParameters(name, _, _)) => list::item(IdentifierText(name));
    coordinator_name: (Declaration::Script(name, _, _, _)) => list::item(IdentifierText(name));
    parameterless_coordinator_name: (Declaration::ScriptWithoutParameters(name, _, _)) => list::item(IdentifierText(name));
    unit_coordinator_name: (Declaration::UnitScript(name, _, _)) => list::item(IdentifierText(name));
    parameterless_unit_coordinator_name: (Declaration::UnitScriptWithoutParameters(name, _)) => list::item(IdentifierText(name));
    helper_name: (Declaration::Function(name, _, _, _)) => list::item(IdentifierText(name));
    parameterless_helper_name: (Declaration::FunctionWithoutParameters(name, _, _)) => list::item(IdentifierText(name));
    unit_helper_name: (Declaration::UnitFunction(name, _, _)) => list::item(IdentifierText(name));
    parameterless_unit_helper_name: (Declaration::UnitFunctionWithoutParameters(name, _)) => list::item(IdentifierText(name));
    empty_script_name: (Declaration::EmptyScript(name)) => list::item(IdentifierText(name));
    empty_script_parameter_name: (Declaration::EmptyScriptWithParameters(name, _)) => list::item(IdentifierText(name));
    empty_script_result_name: (Declaration::EmptyScriptWithResult(name, _)) => list::item(IdentifierText(name));
    empty_script_signature_name: (Declaration::EmptyScriptWithParametersAndResult(name, _, _)) => list::item(IdentifierText(name));
    empty_helper_name: (Declaration::EmptyFunction(name)) => list::item(IdentifierText(name));
    empty_helper_parameter_name: (Declaration::EmptyFunctionWithParameters(name, _)) => list::item(IdentifierText(name));
    empty_helper_result_name: (Declaration::EmptyFunctionWithResult(name, _)) => list::item(IdentifierText(name));
    empty_helper_signature_name: (Declaration::EmptyFunctionWithParametersAndResult(name, _, _)) => list::item(IdentifierText(name));
    abi_constant_names: (AbiDeclaration::Declare(_, signatures)) => AbiConstantNames(signatures);
    #[k::equation(owise)]
    no_function: (_) => [];
}

k::equations! {
    for AbiConstantNames;
    more_abi_constants: (SignatureList::More(head, rest)) =>
        list::concat(AbiConstantNames(head), AbiConstantNames(rest));
    unit_effect_name: (Signature::UnitEffect(name)) => list::item(IdentifierText(name));
    unit_effect_with_parameters_name: (Signature::UnitEffectWithParameters(name, _)) => list::item(IdentifierText(name));
    scalar_effect_name: (Signature::ValueEffect(name, _)) => list::item(IdentifierText(name));
    scalar_effect_with_parameters_name: (Signature::ValueEffectWithParameters(name, _, _)) => list::item(IdentifierText(name));
    event_name: (Signature::Event(name, _)) => list::item(IdentifierText(name));
    event_with_public_parameters_name: (Signature::EventWithPublicParameters(name, _)) => list::item(IdentifierText(name));
    empty_event_name: (Signature::EventWithoutParameters(name)) => list::item(IdentifierText(name));
    #[k::equation(owise)]
    abi_method_is_not_a_constant: (_) => [];
}

k::sorts! { CallableRegistration; SignatureIssue; }

#[k::constructors(sort = CallableRegistration, result = k::KResult, internal)]
pub enum Callables {
    #[k::syntax("#registeredCallables({scope}, {names}, {issues})")]
    Registered {
        scope: Map<BindingName, Binding>,
        names: List<string::String>,
        issues: List<SignatureIssue>,
    },
}

#[k::constructors(sort = SignatureIssue, result = k::KResult, internal)]
pub enum SignatureError {
    #[k::syntax("#callableSignatureError({name}, {reason})")]
    Rejected {
        name: string::String,
        reason: string::String,
    },
}

#[k::function(partial, internal)]
pub fn RegisterModuleCallables(
    source: k::Term<SourceProgram>,
    module: k::Term<string::String>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

#[k::function(total)]
fn RegisteredScope(
    registration: k::Term<CallableRegistration>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for RegisteredScope;
    registered_scope: (Callables::Registered(scope, _, _)) => scope;
}

#[k::function(partial)]
fn RegisterAnnotatedHelper(
    name: k::Term<string::String>,
    target: k::Term<CallTarget>,
    annotation: k::Term<TypeAnnotation>,
    parameters: k::Term<CheckedParameters>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration> {
    RegisterHelperResult(
        name,
        target,
        annotation,
        ScopedFormalAnnotation(annotation, RegisteredScope(registration)),
        parameters,
        registration,
    )
}

#[k::function(partial)]
fn RegisterHelperResult(
    name: k::Term<string::String>,
    target: k::Term<CallTarget>,
    annotation: k::Term<TypeAnnotation>,
    result: k::Term<AnnotationResolution>,
    parameters: k::Term<CheckedParameters>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

k::equations! {
    for RegisterHelperResult;
    source_helper_result: (name, target, annotation, ResolvedAnnotation::Known(layout), params @ ParameterCheck::Ready(_, _),
            registration @ Callables::Registered(scope, _, _)) =>
        PublishCallableSignature(name, target, ScopedKnownTypeReference(annotation, layout, scope), params, registration);
    #[k::equation(owise)]
    existing_helper_signature: (name, target, _, result, params, registration) =>
        RegisterAnnotatedFunction(name, target, result, params, registration);
}

#[k::function(partial)]
fn RegisterAnnotatedFunction(
    name: k::Term<string::String>,
    target: k::Term<CallTarget>,
    result: k::Term<AnnotationResolution>,
    parameters: k::Term<CheckedParameters>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

k::equations! {
    for RegisterAnnotatedFunction;
    #[k::requires(string::ne(reason, "duplicate-parameter"))]
    failed_parameter_annotation: (name, _, _, ParameterCheck::Rejected(reason), Callables::Registered(scope, names, issues)) =>
        Callables::Registered(scope, names, list::concat(issues, list::item(SignatureError::Rejected(name, reason))));
    failed_result_annotation: (name, _, ResolvedAnnotation::Rejected(reason), ParameterCheck::Ready(_, _), Callables::Registered(scope, names, issues)) =>
        Callables::Registered(scope, names, list::concat(issues, list::item(SignatureError::Rejected(name, reason))));
    typed_function_signature: (name, target, ResolvedAnnotation::Known(ty), params @ ParameterCheck::Ready(_, _), registration) =>
        PublishCallableSignature(name, target, Expected::Fixed(ty), params, registration);
    named_record_result_signature: (name, target, ResolvedAnnotation::NamedRecord(record, fields, _),
            params @ ParameterCheck::Ready(_, _), registration) =>
        PublishCallableSignature(name, target, Expected::NamedRecord(record, fields), params, registration);
    declared_enum_result_signature: (name, target, ResolvedAnnotation::DeclaredEnum(reference, _),
            params @ ParameterCheck::Ready(_, _), registration) =>
        PublishCallableSignature(name, target, reference, params, registration);
    // Unsupported forms and duplicate parameter names retain their existing body-check outcomes.
    #[k::equation(owise)]
    unavailable_callable: (_, _, _, _, registration) => registration;
}

#[k::function(partial)]
fn PublishCallableSignature(
    name: k::Term<string::String>,
    target: k::Term<CallTarget>,
    result: k::Term<TypeRef>,
    parameters: k::Term<CheckedParameters>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration>;

#[k::function(total, internal)]
pub fn ValueNameOccupied(
    name: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool> {
    map::in_keys(name, scope) || map::in_keys(Qualified::Event(name), scope)
}

k::equations! {
    for PublishCallableSignature;
    #[k::requires(ValueNameOccupied(name, scope))]
    duplicate_callable_signature: (name, _, _, _, Callables::Registered(scope, names, issues)) =>
        Callables::Registered(scope, names, list::concat(issues, list::item(SignatureError::Rejected(
            name, "function-already-defined"))));
    #[k::requires(!ValueNameOccupied(name, scope))]
    new_callable_signature: (name, target, result, params, Callables::Registered(scope, names, issues)) =>
        Callables::Registered(BindFunctionResult(name, target, result, params, scope),
            list::concat(names, list::item(name)), issues);
}

#[k::function(partial)]
fn RegisterFunction(
    name: k::Term<string::String>,
    target: k::Term<CallTarget>,
    result: k::Term<ValueType>,
    parameters: k::Term<CheckedParameters>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration> {
    RegisterAnnotatedFunction(
        name,
        target,
        ResolvedAnnotation::Known(result),
        parameters,
        registration,
    )
}

#[k::function(partial)]
fn RegisterZeroArguments(
    name: k::Term<string::String>,
    target: k::Term<CallTarget>,
    result: k::Term<AnnotationResolution>,
    registration: k::Term<CallableRegistration>,
) -> k::Term<CallableRegistration> {
    RegisterAnnotatedFunction(
        name,
        target,
        result,
        ParameterCheck::Ready([], map::empty()),
        registration,
    )
}

#[k::function(partial, internal)]
pub fn BindFunction(
    name: k::Term<BindingName>,
    target: k::Term<CallTarget>,
    result: k::Term<ValueType>,
    parameters: k::Term<CheckedParameters>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>> {
    BindFunctionResult(name, target, Expected::Fixed(result), parameters, bindings)
}

#[k::function(partial)]
fn BindFunctionResult(
    name: k::Term<BindingName>,
    target: k::Term<CallTarget>,
    result: k::Term<TypeRef>,
    parameters: k::Term<CheckedParameters>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for BindFunctionResult;
    function_signature: (name, target, result, ParameterCheck::Ready(parameters, _), bindings) =>
        map::update(bindings, name,
            BoundName::Bound(BindingPlace::Function(target, ParameterTypes(parameters, 0)), result, false));
    invalid_parameters: (_, _, _, ParameterCheck::Rejected(_), bindings) => bindings;
}

k::equations! {
    for RegisterModuleCallables;
    public_parameter_coordinator: (Declaration::ScriptWithPublicParameters(name, params, result, _), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterAnnotatedFunction(IdentifierText(name), ScriptTarget(module, name, false), ScopedAnnotation(result, bindings),
            CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    public_parameter_unit_coordinator: (Declaration::UnitScriptWithPublicParameters(name, params, _), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterFunction(IdentifierText(name), ScriptTarget(module, name, false), AggregateType::Unit(),
            CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    public_parameter_helper: (Declaration::FunctionWithPublicParameters(name, params, result, _), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterAnnotatedHelper(IdentifierText(name), Callee::Local(DeclId::Declared(module, DeclKind::Helper(), IdentifierText(name))),
            result, CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    public_parameter_unit_helper: (Declaration::UnitFunctionWithPublicParameters(name, params, _), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterFunction(IdentifierText(name), Callee::Local(DeclId::Declared(module, DeclKind::Helper(), IdentifierText(name))),
            AggregateType::Unit(), CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    scalar_coordinator: (Declaration::Script(name, params, result, _), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterAnnotatedFunction(IdentifierText(name), ScriptTarget(module, name, false),
            ScopedAnnotation(result, bindings), CheckScopedParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    zero_argument_coordinator: (Declaration::ScriptWithoutParameters(name, result, _), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterZeroArguments(IdentifierText(name), ScriptTarget(module, name, false), ScopedAnnotation(result, bindings), registration);
    unit_coordinator: (Declaration::UnitScript(name, params, _), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterFunction(IdentifierText(name), ScriptTarget(module, name, false),
            AggregateType::Unit(), CheckScopedParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    zero_argument_unit_coordinator: (Declaration::UnitScriptWithoutParameters(name, _), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterZeroArguments(IdentifierText(name), ScriptTarget(module, name, false), ResolvedAnnotation::Known(AggregateType::Unit()), registration);
    scalar_helper: (Declaration::Function(name, params, result, _), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterAnnotatedHelper(IdentifierText(name), Callee::Local(DeclId::Declared(module, DeclKind::Helper(), IdentifierText(name))),
            result, CheckScopedParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    zero_argument_helper: (Declaration::FunctionWithoutParameters(name, result, _), module, registration) =>
        RegisterAnnotatedHelper(IdentifierText(name), Callee::Local(DeclId::Declared(module, DeclKind::Helper(), IdentifierText(name))),
            result, ParameterCheck::Ready([], map::empty()), registration);
    unit_helper: (Declaration::UnitFunction(name, params, _), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterFunction(IdentifierText(name), Callee::Local(DeclId::Declared(module, DeclKind::Helper(), IdentifierText(name))),
            AggregateType::Unit(), CheckScopedParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    zero_argument_unit_helper: (Declaration::UnitFunctionWithoutParameters(name, _), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterZeroArguments(IdentifierText(name), Callee::Local(DeclId::Declared(module, DeclKind::Helper(), IdentifierText(name))), ResolvedAnnotation::Known(AggregateType::Unit()), registration);
    empty_script: (Declaration::EmptyScript(name), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterZeroArguments(IdentifierText(name), ScriptTarget(module, name, false), ResolvedAnnotation::Known(AggregateType::Unit()), registration);
    empty_script_with_parameters: (Declaration::EmptyScriptWithParameters(name, params), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterFunction(IdentifierText(name), ScriptTarget(module, name, false),
            AggregateType::Unit(), CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    empty_script_with_result: (Declaration::EmptyScriptWithResult(name, result), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterZeroArguments(IdentifierText(name), ScriptTarget(module, name, false), ScopedAnnotation(result, bindings), registration);
    empty_script_with_signature: (Declaration::EmptyScriptWithParametersAndResult(name, params, result), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterAnnotatedFunction(IdentifierText(name), ScriptTarget(module, name, false),
            ScopedAnnotation(result, bindings), CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    empty_helper: (Declaration::EmptyFunction(name), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterZeroArguments(IdentifierText(name), Callee::Local(DeclId::Declared(module, DeclKind::Helper(), IdentifierText(name))), ResolvedAnnotation::Known(AggregateType::Unit()), registration);
    empty_helper_with_parameters: (Declaration::EmptyFunctionWithParameters(name, params), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterFunction(IdentifierText(name), Callee::Local(DeclId::Declared(module, DeclKind::Helper(), IdentifierText(name))),
            AggregateType::Unit(), CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    empty_helper_with_result: (Declaration::EmptyFunctionWithResult(name, result), module, registration) =>
        RegisterAnnotatedHelper(IdentifierText(name), Callee::Local(DeclId::Declared(module, DeclKind::Helper(), IdentifierText(name))),
            result, ParameterCheck::Ready([], map::empty()), registration);
    empty_helper_with_signature: (Declaration::EmptyFunctionWithParametersAndResult(name, params, result), module, registration @ Callables::Registered(bindings, _, _)) =>
        RegisterAnnotatedHelper(IdentifierText(name), Callee::Local(DeclId::Declared(module, DeclKind::Helper(), IdentifierText(name))),
            result, CheckResourceParameters(params, bindings, ParameterCheck::Ready([], map::empty())), registration);
    #[k::equation(owise)]
    non_callable_declaration: (_, _, registration) => registration;
}

#[cfg(not(typecheck_mode = "graph"))]
#[k::function(partial, internal)]
pub fn ScriptBindings(
    source: k::Term<SourceProgram>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[cfg(not(typecheck_mode = "graph"))]
#[k::function(partial, internal)]
pub fn ScriptBinding(name: k::Term<SourceIdentifier>, ty: k::Term<ValueType>) -> k::Term<Binding> {
    BoundName::Bound(
        BindingPlace::Callable(Callee::Script(IdentifierText(name))),
        Expected::Fixed(ty),
        false,
    )
}

#[cfg(not(typecheck_mode = "graph"))]
#[k::function(partial, internal)]
pub fn BindScriptAnnotation(
    name: k::Term<SourceIdentifier>,
    result: k::Term<AnnotationResolution>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for BindScriptAnnotation;
    resolved_script_binding: (name, ResolvedAnnotation::Known(ty), bindings) =>
        map::update(bindings, IdentifierText(name), ScriptBinding(name, ty));
    #[k::equation(owise)]
    unresolved_script_binding: (_, _, bindings) => bindings;
}

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for ScriptBindings;
    declare_scripts: (SourceDeclarations::More(head, rest), bindings) =>
        ScriptBindings(rest, ScriptBindings(head, bindings));
    scalar_script: (Declaration::ScriptWithoutParameters(name, ty, _), bindings) =>
        BindScriptAnnotation(name, ScopedAnnotation(ty, bindings), bindings);
    unit_script: (Declaration::UnitScriptWithoutParameters(name, _), bindings) =>
        map::update(bindings, IdentifierText(name), ScriptBinding(name, AggregateType::Unit()));
    #[k::equation(owise)]
    other_declaration: (_, bindings) => bindings;
}
