//! Import script declarations from independently packaged contract entries.

use crate::component::{EmitSignatureParameters, WitName, WitResult};
use crate::lower::{EmitParameters, FunctionName, Join, WasmResult};
use k::builtin::{Bool, Int, List, Map, list, map, string};
use starstream_typed_ast::call::{Callee, DeclId, DeclarationId};
use starstream_typed_ast::module_graph::{CheckedImport, Import};
use starstream_typed_ast::{Definition, TypedDefinition};

/// Keep the first occurrence of each resolved export, regardless of local aliases.
#[k::function(partial, internal)]
pub fn CollectCoordinatorImports(
    bindings: k::Term<List<CheckedImport>>,
    index: k::Term<Int>,
    imports: k::Term<List<DeclarationId>>,
) -> k::Term<List<DeclarationId>>;

k::equations! {
    for CollectCoordinatorImports;
    #[k::requires(index == list::size(bindings))]
    bindings_complete: (bindings, index, imports) => imports;
    #[k::requires(index < list::size(bindings))]
    next_binding: (bindings, index, imports) => CollectCoordinatorImports(bindings, index + 1,
        AddCoordinatorImport(list::get(bindings, index), imports));
}

#[k::function(partial)]
fn AddCoordinatorImport(
    binding: k::Term<CheckedImport>,
    imports: k::Term<List<DeclarationId>>,
) -> k::Term<List<DeclarationId>>;

k::equations! {
    for AddCoordinatorImport;
    coordinator: (Import::Binding(_, _, Callee::Coordinator(target), _, _, _), imports) =>
        AppendCoordinator(target, imports, list::contains(target, imports));
    #[k::equation(owise)]
    other_binding: (_, imports) => imports;
}

#[k::function(partial)]
fn AppendCoordinator(
    target: k::Term<DeclarationId>,
    imports: k::Term<List<DeclarationId>>,
    present: k::Term<Bool>,
) -> k::Term<List<DeclarationId>>;

k::equations! {
    for AppendCoordinator;
    duplicate_import: (_, imports, true) => imports;
    new_import: (target, imports, false) => list::concat(imports, list::item(target));
}

#[k::function(partial, internal)]
pub fn MissingDigests(
    imports: k::Term<List<DeclarationId>>,
    index: k::Term<Int>,
    digests: k::Term<Map<string::String, string::String>>,
    missing: k::Term<List<string::String>>,
) -> k::Term<List<string::String>>;

k::equations! {
    for MissingDigests;
    #[k::requires(index == list::size(imports))]
    digests_checked: (imports, index, _, missing) => missing;
    #[k::requires(index < list::size(imports))]
    check_import: (imports, index, digests, missing) => MissingDigests(imports, index + 1, digests,
        CheckDigest(list::get(imports, index), digests, missing));
}

#[k::function(partial)]
fn CheckDigest(
    target: k::Term<DeclarationId>,
    digests: k::Term<Map<string::String, string::String>>,
    missing: k::Term<List<string::String>>,
) -> k::Term<List<string::String>>;

k::equations! {
    for CheckDigest;
    #[k::requires(map::in_keys(module, digests) || list::contains(module, missing))]
    digest_accounted_for: (DeclId::Declared(module, _, _), digests, missing) => missing;
    #[k::requires(!map::in_keys(module, digests) && !list::contains(module, missing))]
    missing_digest: (DeclId::Declared(module, _, _), digests, missing) => list::concat(missing, list::item(module));
}

#[k::function(partial, internal)]
pub fn FindExport(
    definitions: k::Term<List<TypedDefinition>>,
    index: k::Term<Int>,
    name: k::Term<string::String>,
) -> k::Term<TypedDefinition>;

k::equations! {
    for FindExport;
    #[k::requires(index < list::size(definitions))]
    find_export: (definitions, index, name) => FindExportAt(list::get(definitions, index), definitions, index, name);
}

#[k::function(partial)]
fn FindExportAt(
    candidate: k::Term<TypedDefinition>,
    definitions: k::Term<List<TypedDefinition>>,
    index: k::Term<Int>,
    name: k::Term<string::String>,
) -> k::Term<TypedDefinition>;

k::equations! {
    for FindExportAt;
    #[k::requires(string::eq(name, exported))]
    found_export: (Definition::Script(exported, parameters, result, body), _, _, name) =>
        Definition::Script(exported, parameters, result, body);
    #[k::equation(owise)]
    other_export: (_, definitions, index, name) => FindExport(definitions, index + 1, name);
}

#[k::function(partial, internal)]
pub fn RenderCoordinatorCore(
    target: k::Term<DeclarationId>,
    signature: k::Term<TypedDefinition>,
) -> k::Term<string::String>;

k::equations! {
    for RenderCoordinatorCore;
    import_core_function: (DeclId::Declared(module, _, _), Definition::Script(name, parameters, result, _)) =>
        Join(Join("(import \"starstream:contract/scripts\" \"", WitName(name), "\" (func ", FunctionName(module, name)),
            EmitParameters(parameters, 0), WasmResult(result), "))");
}

#[k::function(partial, internal)]
pub fn RenderCoordinatorWit(
    signature: k::Term<TypedDefinition>,
    digest: k::Term<string::String>,
) -> k::Term<string::String>;

k::equations! {
    for RenderCoordinatorWit;
    import_wit_function: (Definition::Script(name, parameters, result, _), digest) =>
        Join(Join("    @external-id(\"", digest, "\")\n    %", WitName(name)),
            string::concat(": func(", EmitSignatureParameters(parameters, 0)), ")", string::concat(WitResult(result), ";\n"));
}
