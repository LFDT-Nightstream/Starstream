//! Static declaration results used by the checker configuration.

use crate::annotations::{AnnotationResolution, ResolvedAnnotation, ScopedAnnotation};
use crate::artifact::{BodyCheck, BodyReport, CheckBodyReportIn, CheckedBody, CheckedBodyReport, SolveBody};
use crate::host::{
    KnownWitImports, KnownWitInterface, KnownWitPackage, SupportsWitImports, TypedWitImports,
    TypedWitPackageImports, WitInterface, WitPackageName,
};
use crate::invoke::FindBinding;
use crate::names::IdentifierText;
use crate::parameters::{CheckResourceParameters, CheckScopedParameters, CheckedParameters, ParameterCheck};
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Destination, EmptyTail, Mode, Qualified};
use crate::token::CheckTokenDeclaration;
use crate::utxo::CheckUtxo;
use k::builtin::{Int, List, Map, list, map, string};
use starstream_syntax::{
    Body, Declaration, SourceDeclaration, SourceIdentifier, UnitSyntax,
    abi::{AbiDeclaration, AbiSignatures},
    aggregate::Aggregate,
    imports::ModuleDeclaration,
    test::TestDeclaration,
    token::Token,
    utxo::Utxo,
};
use starstream_typed_ast::call::DeclarationId;
use starstream_typed_ast::host::HostSignature;
use starstream_typed_ast::test::{Description, TestDescription};
use starstream_typed_ast::token::TokenMemberKind;
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{Definition, TypedDefinition, TypedParameter};

k::sorts! { DefinitionResult; DeclarationWarnings; MemberWarnings; }

#[k::constructors(sort = MemberWarnings, result = k::KResult, internal)]
pub enum MemberWarning {
    #[k::syntax("#constructorWarnings({name}, {warnings})")]
    Constructor { name: string::String, warnings: List<crate::types::BodyWarning> },
    #[k::syntax("#methodWarnings({name}, {warnings})")]
    Method { name: string::String, warnings: List<crate::types::BodyWarning> },
    #[k::syntax("#privateMethodWarnings({declaration}, {name}, {warnings})")]
    PrivateMethod { declaration: DeclarationId, name: string::String, warnings: List<crate::types::BodyWarning> },
    #[k::syntax("#abiMethodWarnings({abi}, {members})")]
    AbiMethods { abi: string::String, members: List<MemberWarnings> },
    #[k::syntax("#tokenMemberWarnings({kind}, {name}, {warnings})")]
    TokenMember { kind: TokenMemberKind, name: string::String, warnings: List<crate::types::BodyWarning> },
}

#[k::constructors(sort = DeclarationWarnings, result = k::KResult, internal)]
pub enum WarningGroup {
    #[k::syntax("#routineWarnings({name}, {warnings})")]
    Routine { name: string::String, warnings: List<crate::types::BodyWarning> },
    #[k::syntax("#utxoWarnings({utxo}, {members})")]
    Utxo { utxo: string::String, members: List<MemberWarnings> },
    #[k::syntax("#tokenWarnings({token}, {members})")]
    Token { token: string::String, members: List<MemberWarnings> },
    #[k::syntax("#unlocatedTestWarnings({description}, {warnings})")]
    UnlocatedTest { description: TestDescription, warnings: List<crate::types::BodyWarning> },
    #[k::syntax("#testWarnings({position}, {description}, {warnings})")]
    Test { position: Int, description: TestDescription, warnings: List<crate::types::BodyWarning> },
}

#[k::constructors(sort = DefinitionResult, result = k::KResult, internal)]
pub enum DeclarationCheck {
    #[k::syntax("#declarationReport({result}, {warnings})")]
    Reported { result: DefinitionResult, warnings: DeclarationWarnings },
    #[k::syntax("#checkedDeclaration({definition})")]
    Ready { definition: TypedDefinition },
    #[k::syntax("#rejectedDeclaration({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#rejectedDeclarationBody({reason})")]
    BodyRejected { reason: crate::types::CheckProblem },
    #[k::syntax("#unsupportedDeclaration({reason})")]
    Unsupported { reason: string::String },
}

#[k::function(partial, internal)]
pub fn CheckDeclaration(
    declaration: k::Term<SourceDeclaration>,
    abis: k::Term<Map<string::String, AbiSignatures>>,
    runtime: k::Term<Map<BindingName, Binding>>,
    catalog: k::Term<Map<string::String, HostSignature>>,
    types: k::Term<Map<string::String, ValueType>>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for CheckDeclaration;
    token: (Token::Token(_, name, parts), _, scope, _, _) => CheckTokenDeclaration(name, parts, scope);
    empty_token: (Token::EmptyToken(_, _), _, _, _, _) => DeclarationCheck::Rejected("token-missing-mint");
    public_parameter_script: (Declaration::ScriptWithPublicParameters(name, params, result, body), _, scope, _, _) =>
        CheckAnnotatedScript(name, ScopedAnnotation(result, scope), body, CheckResourceParameters(params, scope, ParameterCheck::Ready([], map::empty())), scope);
    public_parameter_unit_script: (Declaration::UnitScriptWithPublicParameters(name, params, body), _, scope, _, _) =>
        CheckScript(name, AggregateType::Unit(), body, CheckResourceParameters(params, scope, ParameterCheck::Ready([], map::empty())), scope);
    public_parameter_helper: (Declaration::FunctionWithPublicParameters(name, params, result, body), _, scope, _, _) =>
        PublishHelper(CheckAnnotatedScript(name, ScopedAnnotation(result, scope), body, CheckResourceParameters(params, scope, ParameterCheck::Ready([], map::empty())), scope));
    public_parameter_unit_helper: (Declaration::UnitFunctionWithPublicParameters(name, params, body), _, scope, _, _) =>
        PublishHelper(CheckScript(name, AggregateType::Unit(), body, CheckResourceParameters(params, scope, ParameterCheck::Ready([], map::empty())), scope));
    scalar_script: (Declaration::Script(name, params, result, body), _, runtime, _, _) =>
        CheckAnnotatedScript(name, ScopedAnnotation(result, runtime), body, CheckScopedParameters(params, runtime, ParameterCheck::Ready([], map::empty())), runtime);
    parameterless_script: (Declaration::ScriptWithoutParameters(name, result, body), _, runtime, _, _) =>
        CheckAnnotatedScript(name, ScopedAnnotation(result, runtime), body, ParameterCheck::Ready([], map::empty()), runtime);
    unit_script: (Declaration::UnitScript(name, params, body), _, runtime, _, _) =>
        CheckScript(name, AggregateType::Unit(), body, CheckScopedParameters(params, runtime, ParameterCheck::Ready([], map::empty())), runtime);
    parameterless_unit_script: (Declaration::UnitScriptWithoutParameters(name, body), _, runtime, _, _) =>
        CheckScript(name, AggregateType::Unit(), body, ParameterCheck::Ready([], map::empty()), runtime);
    scalar_helper: (Declaration::Function(name, params, result, body), _, runtime, _, _) =>
        PublishHelper(CheckAnnotatedScript(name, ScopedAnnotation(result, runtime), body, CheckScopedParameters(params, runtime, ParameterCheck::Ready([], map::empty())), runtime));
    parameterless_helper: (Declaration::FunctionWithoutParameters(name, result, body), _, runtime, _, _) =>
        PublishHelper(CheckAnnotatedScript(name, ScopedAnnotation(result, runtime), body, ParameterCheck::Ready([], map::empty()), runtime));
    unit_helper: (Declaration::UnitFunction(name, params, body), _, runtime, _, _) =>
        PublishHelper(CheckScript(name, AggregateType::Unit(), body, CheckScopedParameters(params, runtime, ParameterCheck::Ready([], map::empty())), runtime));
    parameterless_unit_helper: (Declaration::UnitFunctionWithoutParameters(name, body), _, runtime, _, _) =>
        PublishHelper(CheckScript(name, AggregateType::Unit(), body, ParameterCheck::Ready([], map::empty()), runtime));
    empty_script: (Declaration::EmptyScript(name), _, _, _, _) =>
        CheckEmptyScript(name, AggregateType::Unit(), ParameterCheck::Ready([], map::empty()));
    empty_script_with_parameters: (Declaration::EmptyScriptWithParameters(name, params), _, runtime, _, _) =>
        CheckEmptyScript(name, AggregateType::Unit(), CheckResourceParameters(params, runtime, ParameterCheck::Ready([], map::empty())));
    empty_script_with_result: (Declaration::EmptyScriptWithResult(name, result), _, runtime, _, _) =>
        CheckAnnotatedScript(name, ScopedAnnotation(result, runtime), UnitSyntax::Unit(), ParameterCheck::Ready([], map::empty()), runtime);
    empty_script_with_parameters_and_result: (Declaration::EmptyScriptWithParametersAndResult(name, params, result), _, runtime, _, _) =>
        CheckAnnotatedScript(name, ScopedAnnotation(result, runtime), UnitSyntax::Unit(), CheckResourceParameters(params, runtime, ParameterCheck::Ready([], map::empty())), runtime);
    empty_helper: (Declaration::EmptyFunction(name), _, _, _, _) =>
        PublishHelper(CheckEmptyScript(name, AggregateType::Unit(), ParameterCheck::Ready([], map::empty())));
    empty_helper_with_parameters: (Declaration::EmptyFunctionWithParameters(name, params), _, runtime, _, _) =>
        PublishHelper(CheckEmptyScript(name, AggregateType::Unit(), CheckResourceParameters(params, runtime, ParameterCheck::Ready([], map::empty()))));
    empty_helper_with_result: (Declaration::EmptyFunctionWithResult(name, result), _, runtime, _, _) =>
        PublishHelper(CheckAnnotatedScript(name, ScopedAnnotation(result, runtime), UnitSyntax::Unit(), ParameterCheck::Ready([], map::empty()), runtime));
    empty_helper_with_parameters_and_result: (Declaration::EmptyFunctionWithParametersAndResult(name, params, result), _, runtime, _, _) =>
        PublishHelper(CheckAnnotatedScript(name, ScopedAnnotation(result, runtime), UnitSyntax::Unit(), CheckResourceParameters(params, runtime, ParameterCheck::Ready([], map::empty())), runtime));
    named_test: (TestDeclaration::NamedTest(_, description, body), _, runtime, _, _) =>
        CheckEmbeddedTest(Description::Named(description), body, runtime);
    anonymous_test: (TestDeclaration::AnonymousTest(_, body), _, runtime, _, _) =>
        CheckEmbeddedTest(Description::Anonymous(), body, runtime);
    empty_named_test: (TestDeclaration::EmptyNamedTest(_, description), _, runtime, _, _) =>
        CheckEmbeddedTest(Description::Named(description), UnitSyntax::Unit(), runtime);
    empty_anonymous_test: (TestDeclaration::EmptyAnonymousTest(_), _, runtime, _, _) =>
        CheckEmbeddedTest(Description::Anonymous(), UnitSyntax::Unit(), runtime);
    struct_artifact: (Aggregate::Struct(name, _), _, _, _, types) => PublishAggregate(IdentifierText(name), types);
    enum_artifact: (Aggregate::Enum(name, _), _, _, _, types) => PublishAggregate(IdentifierText(name), types);
    empty_struct_artifact: (Aggregate::EmptyStruct(name), _, _, _, types) => PublishAggregate(IdentifierText(name), types);
    empty_enum_artifact: (Aggregate::EmptyEnum(name), _, _, _, types) => PublishAggregate(IdentifierText(name), types);
    #[k::requires(KnownWitPackage(WitPackageName(namespace, package)))]
    checked_wit_package_namespace: (ModuleDeclaration::ImportWitPackageNamespace(alias, namespace, package), _, _, catalog, _) =>
        DeclarationCheck::Ready(Definition::HostImports(TypedWitPackageImports(IdentifierText(alias), WitPackageName(namespace, package), catalog)));
    #[k::requires(!KnownWitPackage(WitPackageName(namespace, package)))]
    unknown_wit_package_namespace: (ModuleDeclaration::ImportWitPackageNamespace(_, namespace, package), _, _, _, _) =>
        DeclarationCheck::Rejected("unknown-import-package");
    #[k::requires(!KnownWitPackage(WitPackageName(namespace, package)))]
    unknown_named_import_package: (ModuleDeclaration::ImportWit(_, namespace, package, _), _, _, _, _) =>
        DeclarationCheck::Rejected("unknown-import-package");
    #[k::requires(KnownWitPackage(WitPackageName(namespace, package))
        && !KnownWitInterface(WitPackageName(namespace, package), IdentifierText(interface)))]
    unknown_named_import_interface: (ModuleDeclaration::ImportWit(_, namespace, package, interface), _, _, _, _) =>
        DeclarationCheck::Rejected("unknown-import-interface");
    #[k::requires(KnownWitPackage(WitPackageName(namespace, package))
        && KnownWitInterface(WitPackageName(namespace, package), IdentifierText(interface))
        && !KnownWitImports(items, WitInterface(namespace, package, interface)))]
    unknown_named_import_member: (ModuleDeclaration::ImportWit(items, namespace, package, interface), _, _, _, _) =>
        DeclarationCheck::Rejected("unknown-import-function");
    #[k::requires(KnownWitPackage(WitPackageName(namespace, package))
        && KnownWitInterface(WitPackageName(namespace, package), IdentifierText(interface))
        && KnownWitImports(items, WitInterface(namespace, package, interface))
        && SupportsWitImports(items, WitInterface(namespace, package, interface), catalog))]
    supported_wit_import: (ModuleDeclaration::ImportWit(items, namespace, package, interface), _, _, catalog, _) =>
        DeclarationCheck::Ready(Definition::HostImports(TypedWitImports(items, WitInterface(namespace, package, interface), catalog)));
    #[k::requires(KnownWitPackage(WitPackageName(namespace, package))
        && KnownWitInterface(WitPackageName(namespace, package), IdentifierText(interface))
        && KnownWitImports(items, WitInterface(namespace, package, interface))
        && !SupportsWitImports(items, WitInterface(namespace, package, interface), catalog))]
    unsupported_wit_import: (ModuleDeclaration::ImportWit(items, namespace, package, interface), _, _, catalog, _) =>
        DeclarationCheck::Unsupported("wit-import");
    checked_abi_declaration: (AbiDeclaration::Declare(name, _), _, scope, _, _) =>
        PublishAbiDefinition(IdentifierText(name), FindBinding(scope, Qualified::Abi(IdentifierText(name))));
    checked_empty_abi_declaration: (AbiDeclaration::EmptyAbi(name), _, scope, _, _) =>
        PublishAbiDefinition(IdentifierText(name), FindBinding(scope, Qualified::Abi(IdentifierText(name))));
    ordered_utxo: (Utxo::Declaration(name, members), _, scope, _, _) =>
        CheckUtxo(name, members, scope);
    empty_utxo: (Utxo::EmptyUtxo(name), _, _, _, _) => DeclarationCheck::Ready(Definition::Utxo(IdentifierText(name), [], []));
    contract_header: (ModuleDeclaration::Contract(), _, _, _, _) => DeclarationCheck::Ready(Definition::Contract());
    path_import_names: (ModuleDeclaration::ImportNames(_, _), _, _, _, _) => DeclarationCheck::Unsupported("module-import");
    path_import_namespace: (ModuleDeclaration::ImportNamespace(_, _), _, _, _, _) => DeclarationCheck::Unsupported("module-import");
    path_import_dependency: (ModuleDeclaration::ImportDependency(_), _, _, _, _) => DeclarationCheck::Unsupported("module-import");
}

#[k::function(total)]
fn PublishAbiDefinition(name: k::Term<string::String>, binding: k::Term<Binding>) -> k::Term<DefinitionResult>;

k::equations! {
    for PublishAbiDefinition;
    checked_methods: (name, BoundName::Bound(BindingPlace::AbiDeclaration(methods), _, _)) =>
        DeclarationCheck::Ready(Definition::Abi(name, methods));
    #[k::equation(owise)]
    absent_checked_signature: (_, _) => DeclarationCheck::Unsupported("abi-signature");
}

#[k::function(partial, internal)]
pub fn PublishAggregate(
    name: k::Term<string::String>, types: k::Term<Map<string::String, ValueType>>,
) -> k::Term<DefinitionResult> {
    if map::in_keys(name, types) {
        DeclarationCheck::Ready(Definition::Aggregate(name, map::get(types, name)))
    } else {
        DeclarationCheck::Unsupported("aggregate-type-annotation")
    }
}

#[k::function(partial, internal)]
pub fn CheckEmbeddedTest(
    description: k::Term<TestDescription>, body: k::Term<Body>, runtime: k::Term<Map<BindingName, Binding>>,
) -> k::Term<DefinitionResult> {
    PublishTestReport(description, CheckBodyReportIn(body, AggregateType::Unit(), runtime, Mode::Ordinary()))
}

#[k::function(total, internal)]
pub fn PublishTypedTest(description: k::Term<TestDescription>, body: k::Term<CheckedBody>) -> k::Term<DefinitionResult>;

k::equations! {
    for PublishTypedTest;
    ready_test: (description, BodyCheck::Ready(_, body)) => DeclarationCheck::Ready(Definition::Test(description, body));
    reject_test: (_, BodyCheck::Rejected(reason)) => DeclarationCheck::BodyRejected(reason);
    unsupported_test: (_, BodyCheck::Unsupported(reason)) => DeclarationCheck::Unsupported(reason);
}

#[k::function(total, internal)]
pub fn PublishHelper(result: k::Term<DefinitionResult>) -> k::Term<DefinitionResult>;

k::equations! {
    for PublishHelper;
    reported_helper: (DeclarationCheck::Reported(result, warnings)) =>
        DeclarationCheck::Reported(PublishHelper(result), warnings);
    valid_helper: (DeclarationCheck::Ready(Definition::Script(name, params, result, body))) =>
        DeclarationCheck::Ready(Definition::Helper(name, params, result, body));
    #[k::equation(owise)]
    invalid_helper: (result) => result;
}

#[k::function(partial, internal)]
pub fn CheckAnnotatedScript(
    name: k::Term<SourceIdentifier>, result: k::Term<AnnotationResolution>, body: k::Term<Body>,
    parameters: k::Term<CheckedParameters>, runtime: k::Term<Map<BindingName, Binding>>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for CheckAnnotatedScript;
    checked_result_type: (name, ResolvedAnnotation::Known(ty), body, parameters, runtime) =>
        CheckScript(name, ty, body, parameters, runtime);
    unknown_result_type: (_, ResolvedAnnotation::Rejected(reason), _, _, _) => DeclarationCheck::Rejected(reason);
    unsupported_result_type: (_, ResolvedAnnotation::Unsupported(), _, _, _) => DeclarationCheck::Unsupported("result-type");
}

#[k::function(partial, internal)]
pub fn CheckScript(
    name: k::Term<SourceIdentifier>,
    result: k::Term<ValueType>,
    body: k::Term<Body>,
    parameters: k::Term<CheckedParameters>,
    runtime: k::Term<Map<BindingName, Binding>>,
) -> k::Term<DefinitionResult>;

#[k::function(partial, internal)]
pub fn CheckEmptyScript(
    name: k::Term<SourceIdentifier>, result: k::Term<ValueType>, parameters: k::Term<CheckedParameters>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for CheckEmptyScript;
    check_empty_body: (name, result, ParameterCheck::Ready(parameters, _)) =>
        PublishScript(IdentifierText(name), parameters, SolveBody(result, EmptyTail(Destination::Returns(result, Mode::Ordinary()))));
    bad_empty_parameter: (_, _, ParameterCheck::Rejected(reason)) => DeclarationCheck::Rejected(reason);
    unsupported_empty_parameter: (_, _, ParameterCheck::Unsupported()) => DeclarationCheck::Unsupported("parameter-type");
}

#[k::function(total, internal)]
pub fn PublishScript(
    name: k::Term<string::String>,
    params: k::Term<List<TypedParameter>>,
    body: k::Term<CheckedBody>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for CheckScript;
    check_script_body: (name, result, body, ParameterCheck::Ready(parameters, bindings), runtime) =>
        PublishScriptReport(IdentifierText(name), parameters, CheckBodyReportIn(body, result, map::update_all(runtime, bindings), Mode::Ordinary()));
    bad_parameter: (_, _, _, ParameterCheck::Rejected(reason), _) => DeclarationCheck::Rejected(reason);
    unsupported_parameter: (_, _, _, ParameterCheck::Unsupported(), _) => DeclarationCheck::Unsupported("parameter-type");
}

k::equations! {
    for PublishScript;
    publish_valid_script: (name, params, BodyCheck::Ready(result, body)) =>
        DeclarationCheck::Ready(Definition::Script(name, params, result, body));
    reject_invalid_script: (_, _, BodyCheck::Rejected(reason)) => DeclarationCheck::BodyRejected(reason);
    missing_artifact_form: (_, _, BodyCheck::Unsupported(reason)) => DeclarationCheck::Unsupported(reason);
}

#[k::function(total)]
fn PublishScriptReport(
    name: k::Term<string::String>, parameters: k::Term<List<TypedParameter>>, report: k::Term<CheckedBodyReport>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for PublishScriptReport;
    clean_script: (name, parameters, BodyReport::Checked(body, [])) => PublishScript(name, parameters, body);
    warned_script: (name, parameters, BodyReport::Checked(body, [first, rest @ ..])) =>
        DeclarationCheck::Reported(PublishScript(name, parameters, body),
            WarningGroup::Routine(name, list::concat(list::item(first), rest)));
}

#[k::function(total, internal)]
pub fn FirstReason(previous: k::Term<string::String>, next: k::Term<string::String>) -> k::Term<string::String> {
    if string::eq(previous, "") { next } else { previous }
}

#[k::function(total, internal)]
pub fn FailureOutcome(previous: k::Term<string::String>, later: k::Term<string::String>) -> k::Term<string::String> {
    if string::eq(previous, "") { later } else { "rejected" }
}

#[k::function(total)]
fn PublishTestReport(description: k::Term<TestDescription>, report: k::Term<CheckedBodyReport>) -> k::Term<DefinitionResult>;

k::equations! {
    for PublishTestReport;
    clean_test: (description, BodyReport::Checked(body, [])) => PublishTypedTest(description, body);
    warned_test: (description, BodyReport::Checked(body, [first, rest @ ..])) =>
        DeclarationCheck::Reported(PublishTypedTest(description, body),
            WarningGroup::UnlocatedTest(description, list::concat(list::item(first), rest)));
}

#[k::function(total, internal)]
pub fn LocateReportedDeclaration(result: k::Term<DefinitionResult>, position: k::Term<Int>) -> k::Term<DefinitionResult>;

k::equations! {
    for LocateReportedDeclaration;
    test_source_position: (DeclarationCheck::Reported(result, WarningGroup::UnlocatedTest(description, warnings)), position) =>
        DeclarationCheck::Reported(result, WarningGroup::Test(position, description, warnings));
    #[k::equation(owise)]
    other_declaration: (result, _) => result;
}
