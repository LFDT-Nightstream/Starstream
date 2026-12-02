//! Static declaration results used by the checker configuration.

use crate::abi::{SupportsAbiSignatures, TypedAbiMethods};
use crate::annotations::Annotated;
use crate::artifact::{BodyCheck, CheckBody, CheckedBody};
use crate::host::{SupportsWitImports, TypedWitImports, WitInterface};
use crate::names::IdentifierText;
use crate::plan::Binding;
use crate::parameters::{CheckParameters, CheckedParameters, ParameterCheck};
use crate::utxo::{CheckFields, CheckUtxo, FieldsCheck};
use k::builtin::{List, Map, map, string};
use starstream_syntax::{
    Body, Declaration, SourceDeclaration, SourceIdentifier, abi::{AbiDeclaration, AbiSignatures},
    imports::ModuleDeclaration, utxo::Utxo,
};
use starstream_typed_ast::host::HostSignature;
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{Definition, TypedDefinition, TypedParameter};

k::sorts! { DefinitionResult; }

#[k::constructors(sort = DefinitionResult, result = k::KResult, internal)]
pub enum DeclarationCheck {
    #[k::syntax("#checkedDeclaration({definition})")]
    Ready { definition: TypedDefinition },
    #[k::syntax("#rejectedDeclaration({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedDeclaration({reason})")]
    Unsupported { reason: string::String },
}


#[k::function(partial, internal)]
pub fn CheckDeclaration(
    declaration: k::Term<SourceDeclaration>,
    abis: k::Term<Map<SourceIdentifier, AbiSignatures>>,
    runtime: k::Term<Map<SourceIdentifier, Binding>>,
    catalog: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for CheckDeclaration;
    scalar_script: (Declaration::Script(name, params, result, body), _, runtime, _) =>
        CheckScript(name, Annotated(result), body, CheckParameters(params, ParameterCheck::Ready([], map::empty())), runtime);
    parameterless_script: (Declaration::ScriptWithoutParameters(name, result, body), _, runtime, _) =>
        CheckScript(name, Annotated(result), body, ParameterCheck::Ready([], map::empty()), runtime);
    unit_script: (Declaration::UnitScript(name, params, body), _, runtime, _) =>
        CheckScript(name, AggregateType::Unit(), body, CheckParameters(params, ParameterCheck::Ready([], map::empty())), runtime);
    parameterless_unit_script: (Declaration::UnitScriptWithoutParameters(name, body), _, runtime, _) =>
        CheckScript(name, AggregateType::Unit(), body, ParameterCheck::Ready([], map::empty()), runtime);
    #[k::requires(SupportsWitImports(items, WitInterface(namespace, package, interface), catalog))]
    supported_wit_import: (ModuleDeclaration::ImportWit(items, namespace, package, interface), _, _, catalog) =>
        DeclarationCheck::Ready(Definition::HostImports(TypedWitImports(items, WitInterface(namespace, package, interface), catalog)));
    #[k::requires(!SupportsWitImports(items, WitInterface(namespace, package, interface), catalog))]
    unsupported_wit_import: (ModuleDeclaration::ImportWit(items, namespace, package, interface), _, _, catalog) =>
        DeclarationCheck::Unsupported("wit-import");
    #[k::requires(string::eq(IdentifierText(name), "Token"))]
    reserved_abi: (AbiDeclaration::Declare(name, _), _, _, _) => DeclarationCheck::Rejected("reserved-abi-name");
    #[k::requires(string::ne(IdentifierText(name), "Token") && SupportsAbiSignatures(methods))]
    checked_abi: (AbiDeclaration::Declare(name, methods), _, _, _) =>
        DeclarationCheck::Ready(Definition::Abi(IdentifierText(name), TypedAbiMethods(methods)));
    #[k::requires(string::ne(IdentifierText(name), "Token") && !SupportsAbiSignatures(methods))]
    unsupported_abi: (AbiDeclaration::Declare(name, methods), _, _, _) => DeclarationCheck::Unsupported("abi-signature");
    stored_utxo: (Utxo::WithStorage(name, fields, members), abis, _, _) =>
        CheckUtxo(name, CheckFields(fields, FieldsCheck::Ready([], map::empty())), members, abis);
    storage_free_utxo: (Utxo::WithoutStorage(name, members), abis, _, _) =>
        CheckUtxo(name, FieldsCheck::Ready([], map::empty()), members, abis);
    contract_header: (ModuleDeclaration::Contract(), _, _, _) => DeclarationCheck::Ready(Definition::Contract());
    path_import_names: (ModuleDeclaration::ImportNames(_, _), _, _, _) => DeclarationCheck::Unsupported("module-import");
    path_import_namespace: (ModuleDeclaration::ImportNamespace(_, _), _, _, _) => DeclarationCheck::Unsupported("module-import");
    path_import_dependency: (ModuleDeclaration::ImportDependency(_), _, _, _) => DeclarationCheck::Unsupported("module-import");
}

#[k::function(partial, internal)]
pub fn CheckScript(
    name: k::Term<SourceIdentifier>, result: k::Term<ValueType>, body: k::Term<Body>,
    parameters: k::Term<CheckedParameters>,
    runtime: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<DefinitionResult>;

#[k::function(total, internal)]
pub fn PublishScript(
    name: k::Term<string::String>, params: k::Term<List<TypedParameter>>,
    body: k::Term<CheckedBody>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for CheckScript;
    check_script_body: (name, result, body, ParameterCheck::Ready(parameters, bindings), runtime) =>
        PublishScript(IdentifierText(name), parameters, CheckBody(body, result, map::update_all(runtime, bindings)));
    bad_parameter: (_, _, _, ParameterCheck::Rejected(reason), _) => DeclarationCheck::Rejected(reason);
    unsupported_parameter: (_, _, _, ParameterCheck::Unsupported(), _) => DeclarationCheck::Unsupported("parameter-type");
}

k::equations! {
    for PublishScript;
    publish_valid_script: (name, params, BodyCheck::Ready(result, body)) =>
        DeclarationCheck::Ready(Definition::Script(name, params, result, body));
    reject_invalid_script: (_, _, BodyCheck::Rejected(reason)) => DeclarationCheck::Rejected(reason);
    missing_artifact_form: (_, _, BodyCheck::Unsupported(reason)) => DeclarationCheck::Unsupported(reason);
}
