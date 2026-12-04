//! Check dependency-ordered source modules with the same declaration rules as single files.

use crate::abi::CollectAbis;
use crate::aggregate::{AggregateRegistrationError, AggregateRegistry, AggregateTypes, ImportTypeScope, RegisteredGraphAggregates, RegisteredCallableNames, RegisteredTypeScope, RegistrationFailureOutcome, DeclarationIssues};
use crate::calls::{CallableRegistration, Callables, ModuleExports, ModuleBodyScope, ReserveLocalAbiConstants, SignatureError, SignatureIssue};
use crate::declaration::{CheckDeclaration, DeclarationCheck, DeclarationWarnings, DefinitionResult, FailureOutcome, FirstReason, LocateReportedDeclaration};
use crate::effects::{EffectDeclarations, EffectDefinitions};
use crate::host::{CatalogWithStandardEffects, NamedWitOutcome, TypedWitNamespaceImports, WitInterface, WitInterfaceMembers};
use crate::link::{
    ExportLocalTypes, ImportCheck, LinkImports, LinkIssue, LinkIssueReason, Linked, ModuleDeclarations,
    ModuleLinkIssue, Published,
};
use crate::names::IdentifierText;
use crate::plan::{Binding, BindingName, BindingPlace, BoundName};
use crate::resource_flow::HasDefiniteResourceReuse;
use crate::resource_scope::EventDefinitions;
use crate::types::Expected;
use k::builtin::{Bool, Int, KSequence, List, Map, Set, list, map, set, string};
use starstream_syntax::abi::AbiSignatures;
use starstream_syntax::imports::ModuleDeclaration;
use starstream_syntax::module_graph::{
    Graph as SourceGraph, Module as SourceModule, ModuleNode, SourceModuleGraph,
};
use starstream_syntax::{SourceDeclaration, SourceDeclarations, SourceProgram};
use starstream_typed_ast::call::{CallTarget, Callee, DeclarationId};
use starstream_typed_ast::host::HostSignature;
use starstream_typed_ast::module_graph::{
    CheckedImport, Graph as CheckedGraph, Module as CheckedModule, TypedModule, TypedModuleGraph,
    WasmExport, WasmFunction,
};
use starstream_typed_ast::value_type::ValueType;
use starstream_typed_ast::{Definition, Program, TypedDefinition, TypedProgram};

k::sorts! { GraphStep: k::KItem; ModuleDiagnostic; ModuleWarnings; }

#[k::constructors(sort = ModuleWarnings, result = k::KResult, internal)]
pub enum ModuleWarning {
    #[k::syntax("#moduleWarnings({module}, {declaration})")]
    Reported { module: string::String, declaration: DeclarationWarnings },
}

#[k::constructors(sort = ModuleDiagnostic, result = k::KResult, internal)]
pub enum Diagnostic {
    #[k::syntax("#moduleDiagnosticAt({diagnostic}, {origin})")]
    At { diagnostic: ModuleDiagnostic, origin: starstream_typed_ast::call::SourceOrigin },
    #[k::syntax("#noModuleDiagnostic")]
    None(),
    #[k::syntax("#moduleDiagnostic({module}, {issue})")]
    Import { module: string::String, issue: ModuleLinkIssue },
    #[k::syntax("#moduleSignatureDiagnostic({module}, {name}, {reason})")]
    Signature { module: string::String, name: string::String, reason: string::String },
    #[k::syntax("#moduleBodyDiagnostic({module}, {reason})")]
    Body { module: string::String, reason: string::String },
    #[k::syntax("#moduleArgumentMismatch({module}, {callee}, {position})")]
    ArgumentMismatch { module: string::String, callee: CallTarget, position: Int },
    #[k::syntax("#moduleAbiMethodArity({module}, {abi}, {method}, {expected}, {found})")]
    AbiMethodArity {
        module: string::String,
        abi: DeclarationId,
        method: string::String,
        expected: Int,
        found: Int,
    },
    #[k::syntax("#moduleAbiMethodReturn({module}, {abi}, {method})")]
    AbiMethodReturn {
        module: string::String,
        abi: DeclarationId,
        method: string::String,
    },
    #[k::syntax("#moduleUnknownNamespace({module}, {name})")]
    UnknownNamespace { module: string::String, name: string::String },
}

#[k::constructors(sort = GraphStep, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#openSourceGraph({graph})")]
    Open { graph: SourceModuleGraph },
    #[k::syntax("#nextSourceModule")]
    Next(),
    #[k::syntax("#linkSourceModule({source})")]
    RegisterModule { source: SourceProgram },
    #[k::syntax("#openLinkedSource({source}, {linked})")]
    OpenModule { source: SourceProgram, linked: ImportCheck },
    #[k::syntax("#checkLocalDeclarations({source}, {imports}, {registration})")]
    RegisterLocalTypes { source: SourceProgram, imports: List<CheckedImport>, registration: AggregateRegistry },
    #[k::syntax("#publishCallableSignatures({source}, {aggregate_types}, {imports}, {callables})")]
    PublishSignatures {
        source: SourceProgram,
        aggregate_types: Map<string::String, ValueType>,
        imports: List<CheckedImport>,
        callables: CallableRegistration,
    },
    #[k::syntax("#checkModuleBodies({source}, {aggregate_types}, {issues})")]
    CheckBodies { source: SourceProgram, aggregate_types: Map<string::String, ValueType>, issues: List<SignatureIssue> },
    #[k::syntax("#visitModuleDeclaration({source}, {aggregate_types}, {position})")]
    Visit { source: SourceProgram, aggregate_types: Map<string::String, ValueType>, position: Int },
    #[k::syntax("#appendModuleDeclaration({result})")]
    Append { result: DefinitionResult },
    #[k::syntax("#sealTypedModule")]
    Seal(),
    #[k::syntax("#stopGraphCheck")]
    Stop(),
}

#[k::configuration]
pub struct CheckGraph {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub pending: List<ModuleNode>,
    #[k::cell]
    pub entries: List<string::String>,
    #[k::cell]
    pub seen: Set<string::String>,
    #[k::cell(name = "moduleId")]
    pub module_id: string::String,
    #[k::cell]
    pub imports: Map<string::String, string::String>,
    #[k::cell(name = "resolvedImports")]
    pub resolved_imports: List<CheckedImport>,
    #[k::cell(name = "moduleDeclarations")]
    pub module_declarations: Map<string::String, ModuleDeclarations>,
    #[k::cell]
    pub abis: Map<string::String, AbiSignatures>,
    #[k::cell(name = "callableBindings")]
    pub callable_bindings: Map<BindingName, Binding>,
    #[k::cell(name = "witBindings")]
    pub wit_bindings: Map<string::String, HostSignature>,
    #[k::cell(name = "wasmExports")]
    pub wasm_exports: Map<string::String, List<WasmExport>>,
    #[k::cell]
    pub definitions: List<TypedDefinition>,
    #[k::cell(name = "moduleBodyFailed")]
    pub module_body_failed: Bool,
    #[k::cell]
    pub modules: List<TypedModule>,
    #[k::cell(name = "typedModuleGraph")]
    pub typed_module_graph: TypedModuleGraph,
    #[k::cell]
    pub outcome: string::String,
    #[k::cell]
    pub reason: string::String,
    #[k::cell(name = "moduleDiagnostic")]
    pub module_diagnostic: ModuleDiagnostic,
    #[k::cell(name = "moduleDiagnostics")]
    pub module_diagnostics: List<ModuleDiagnostic>,
    #[k::cell]
    pub warnings: List<ModuleWarnings>,
}

impl CheckGraph {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] graph: SourceModuleGraph,
        #[k::config_var(name = "WIT_BINDINGS", default = map::empty())] catalog: Map<
            string::String,
            HostSignature,
        >,
        #[k::config_var(name = "WASM_EXPORTS", default = map::empty())]
        wasm_exports: Map<string::String, List<WasmExport>>,
    ) -> Self {
        Self {
            k: k::k![Control::Open(graph)],
            pending: [],
            entries: [],
            seen: set::empty(),
            module_id: "",
            imports: map::empty(),
            resolved_imports: [],
            module_declarations: map::empty(),
            abis: map::empty(),
            callable_bindings: map::empty(),
            wit_bindings: CatalogWithStandardEffects(catalog),
            wasm_exports,
            definitions: [],
            module_body_failed: false,
            modules: [],
            typed_module_graph: CheckedGraph::Modules([], []),
            outcome: "running",
            reason: "",
            module_diagnostic: Diagnostic::None(),
            module_diagnostics: [],
            warnings: [],
        }
    }
}

k::rules! {
    for CheckGraph;

    open_graph: {
        k: [Control::Open(SourceGraph::Modules(modules, roots))], pending: _, entries: _,
    } => { k: [Control::Next()], pending: modules, entries: roots };

    #[k::requires(!set::contains(id, seen))]
    begin_module: {
        k: [Control::Next()], pending: [SourceModule::Module(id, ast, edges), rest @ ..],
        seen, module_id: _, imports: _,
    } => {
        k: [Control::RegisterModule(ast)],
        pending: rest, module_id: id, imports: edges,
    };

    #[k::requires(!set::contains(id, seen) && !set::contains(id, set::from_list(entries)) && map::in_keys(id, wasm_exports))]
    register_wasm_module: {
        k: [Control::Next()], pending: [SourceModule::Wasm(id, _), rest @ ..], entries, seen,
        wasm_exports, module_declarations: declarations, modules,
    } => {
        k: [Control::Next()], pending: rest,
        seen: set::union(seen, set::item(id)),
        module_declarations: map::update(declarations, id, PublishWasmExports(id,
            map::get(wasm_exports, id), Published::Exports(map::empty(), []))),
        modules: list::concat(modules, list::item(CheckedModule::Wasm(id, map::get(wasm_exports, id)))),
    };

    #[k::requires(!set::contains(id, seen) && set::contains(id, set::from_list(entries)))]
    binary_module_is_not_a_contract: {
        k: [Control::Next()], pending: [SourceModule::Wasm(id, _), ..], entries, seen, outcome: _, reason,
    } => { k: [], outcome: "rejected", reason: FirstReason(reason, "wasm-module-entry") };

    #[k::requires(!set::contains(id, seen) && !set::contains(id, set::from_list(entries)) && !map::in_keys(id, wasm_exports))]
    missing_wasm_metadata: {
        k: [Control::Next()], pending: [SourceModule::Wasm(id, _), ..], entries, seen,
        wasm_exports, outcome: _, reason,
    } => { k: [], outcome: FailureOutcome(reason, "unsupported"), reason: FirstReason(reason, "missing-wasm-exports") };

    link_module: {
        k: [Control::RegisterModule(ast)], imports: edges, module_declarations: declarations, wit_bindings,
    } => {
        k: [Control::OpenModule(ast, LinkImports(ast, edges, declarations, wit_bindings, Linked::Ready(
            ReserveLocalAbiConstants(ast, ImportTypeScope()), [])))],
    };

    register_local_types: {
        k: [Control::OpenModule(ast, Linked::Ready(scope, bindings))], module_id: id,
    } => {
        k: [Control::RegisterLocalTypes(ast, bindings, RegisteredGraphAggregates(ast, id, scope))],
    };

    #[k::requires(string::eq(AggregateRegistrationError(registration), ""))]
    prepare_local_signatures: {
        k: [Control::RegisterLocalTypes(ast, bindings, registration)], module_id: id,
    } => {
        k: [Control::PublishSignatures(ast, AggregateTypes(registration), bindings,
            Callables::Registered(ModuleBodyScope(ast, id, RegisteredTypeScope(registration)),
                RegisteredCallableNames(registration), DeclarationIssues(registration)))],
    };

    publish_callable_signatures: {
        k: [Control::PublishSignatures(ast, types, bindings, Callables::Registered(scope, names, issues))],
        module_id: id, entries, module_declarations: declarations, callable_bindings: _, resolved_imports: _,
    } => {
        k: [Control::CheckBodies(ast, types, issues)],
        callable_bindings: scope, resolved_imports: bindings,
        module_declarations: map::update(declarations, id,
            Published::Exports(ExportLocalTypes(ast, types, scope,
                ModuleExports(ast, id, set::contains(id, set::from_list(entries)), scope, names)), names)),
    };

    open_module_bodies: {
        k: [Control::CheckBodies(ast, types, [])], module_id: id, abis: _, definitions: _, module_body_failed: _,
    } => {
        k: [Control::Visit(ast, types, 0), Control::Seal()],
        abis: CollectAbis(ast, map::empty()),
        definitions: list::concat(EventDefinitions(ast, id), EffectDefinitions(EffectDeclarations(ast), 0)),
        module_body_failed: false,
    };

    skip_bodies_after_signature_errors: {
        k: [Control::CheckBodies(_, _, [SignatureError::Rejected(name, error), rest @ ..])],
        module_id: id, seen, definitions: _, module_body_failed: _, reason, module_diagnostic, module_diagnostics: diagnostics,
    } => {
        k: [Control::Next()], seen: set::union(seen, set::item(id)), definitions: [], module_body_failed: false,
        reason: FirstReason(reason, error),
        module_diagnostic: FirstModuleDiagnostic(reason, module_diagnostic, Diagnostic::Signature(id, name, error)),
        module_diagnostics: list::concat(diagnostics,
            list::concat(list::item(Diagnostic::Signature(id, name, error)), SignatureDiagnostics(id, rest))),
    };

    #[k::requires(string::ne(AggregateRegistrationError(registration), ""))]
    invalid_module_registration: {
        k: [Control::RegisterLocalTypes(_, _, registration)], outcome: _, reason,
    } => { k: [], outcome: FailureOutcome(reason, RegistrationFailureOutcome(registration)), reason: FirstReason(reason, AggregateRegistrationError(registration)) };

    #[k::requires(RecoverableImportIssue(issue))]
    reject_module_imports: {
        k: [Control::OpenModule(_, Linked::Rejected(issue))], module_id: module, seen,
        module_declarations: declarations, reason, module_diagnostic, module_diagnostics: diagnostics,
    } => {
        k: [Control::Next()], seen: set::union(seen, set::item(module)),
        module_declarations: map::update(declarations, module, Published::Exports(map::empty(), [])),
        reason: FirstReason(reason, LinkIssueReason(issue)),
        module_diagnostic: FirstModuleDiagnostic(reason, module_diagnostic, Diagnostic::Import(module, issue)),
        module_diagnostics: list::concat(diagnostics, list::item(Diagnostic::Import(module, issue))),
    };

    #[k::requires(!RecoverableImportIssue(issue))]
    invalid_link: {
        k: [Control::OpenModule(_, Linked::Rejected(issue))], module_id: module,
        outcome: _, reason, module_diagnostic, module_diagnostics: diagnostics,
    } => {
        k: [], outcome: FailureOutcome(reason, LinkOutcome(LinkIssueReason(issue))),
        reason: FirstReason(reason, LinkIssueReason(issue)),
        module_diagnostic: FirstModuleDiagnostic(reason, module_diagnostic, Diagnostic::Import(module, issue)),
        module_diagnostics: list::concat(diagnostics, list::item(Diagnostic::Import(module, issue))),
    };

    #[k::requires(set::contains(id, seen))]
    duplicate_module: {
        k: [Control::Next()], pending: [SourceModule::Module(id, _, _), ..], seen, outcome: _, reason,
    } => { k: [], outcome: "rejected", reason: FirstReason(reason, "duplicate-module") };

    #[k::requires(set::contains(id, seen))]
    duplicate_wasm_module: {
        k: [Control::Next()], pending: [SourceModule::Wasm(id, _), ..], seen, outcome: _, reason,
    } => { k: [], outcome: "rejected", reason: FirstReason(reason, "duplicate-module") };

    visit_declarations: {
        k: [Control::Visit(SourceDeclarations::More(head, rest), types, position), ..],
    } => { k: [Control::Visit(head, types, position), Control::Visit(rest, types, position + 1), ..] };

    visit_empty_module: { k: [Control::Visit(SourceDeclarations::Empty(), _, _), ..] } => { k: [..] };

    visit_declaration: {
        k: [Control::Visit(declaration, types, position), ..], abis, callable_bindings, wit_bindings, imports, seen,
    } => { k: [Control::Append(LocateReportedDeclaration(CheckModuleDeclaration(declaration, abis, callable_bindings, wit_bindings, imports, seen, types), position)), ..] }
        where declaration: SourceDeclaration;

    append_warnings: {
        k: [Control::Append(DeclarationCheck::Reported(result, report)), ..], module_id: module, warnings,
    } => {
        k: [Control::Append(result), ..], warnings: list::concat(warnings, list::item(ModuleWarning::Reported(module, report))),
    };

    append_definition: {
        k: [Control::Append(DeclarationCheck::Ready(definition)), ..], definitions,
    } => { k: [..], definitions: list::concat(definitions, list::item(definition)) };

    reject_body: {
        k: [Control::Append(DeclarationCheck::BodyRejected(error)), ..],
        module_id: module, module_body_failed: _, reason, module_diagnostics: diagnostics,
    } => {
        k: [..], module_body_failed: true, reason: FirstReason(reason, crate::types::ProblemReason(error)),
        module_diagnostics: list::concat(diagnostics, list::item(BodyDiagnostic(module, error))),
    };

    reject_definition: {
        k: [Control::Append(DeclarationCheck::Rejected(error)), ..], outcome: _, reason,
    } => { k: [Control::Stop(), ..], outcome: "rejected", reason: FirstReason(reason, error) };

    unsupported_definition: {
        k: [Control::Append(DeclarationCheck::Unsupported(error)), ..], outcome: _, reason,
    } => { k: [Control::Stop(), ..], outcome: FailureOutcome(reason, "unsupported"), reason: FirstReason(reason, error) };

    #[k::requires(!HasDefiniteResourceReuse(id, definitions))]
    seal_module: {
        k: [Control::Seal()], module_id: id, module_body_failed: false,
        definitions, imports, resolved_imports, seen, modules,
    } => {
        k: [Control::Next()],
        seen: set::union(seen, set::item(id)),
        modules: list::concat(modules, list::item(PublishModule(id, Program::Definitions(definitions), imports, resolved_imports))),
    };

    #[k::requires(HasDefiniteResourceReuse(id, definitions))]
    reject_resource_reuse: {
        k: [Control::Seal()], module_id: id, module_body_failed: false,
        definitions, seen, reason, module_diagnostics: diagnostics,
    } => {
        k: [Control::Next()], seen: set::union(seen, set::item(id)), definitions: [],
        reason: FirstReason(reason, "consumed-resource-reuse"),
        module_diagnostics: list::concat(diagnostics, list::item(Diagnostic::Body(id, "consumed-resource-reuse"))),
    };

    discard_failed_module_body: {
        k: [Control::Seal()], module_id: id, module_body_failed: true, definitions: _, seen,
    } => { k: [Control::Next()], definitions: [], seen: set::union(seen, set::item(id)) };

    #[k::requires(set::is_subset(set::from_list(entries), seen))]
    #[k::requires(string::eq(reason, ""))]
    publish_graph: {
        k: [Control::Next()], pending: [], entries, seen, modules, outcome: _, reason, typed_module_graph: _,
    } => { k: [], outcome: "completed", typed_module_graph: CheckedGraph::Modules(modules, entries) };

    #[k::requires(!set::is_subset(set::from_list(entries), seen))]
    missing_entry: {
        k: [Control::Next()], pending: [], entries, seen, outcome: _, reason,
    } => { k: [], outcome: "rejected", reason: FirstReason(reason, "missing-module-entry") };

    #[k::requires(set::is_subset(set::from_list(entries), seen))]
    #[k::requires(string::ne(reason, ""))]
    fail_graph_after_body_recovery: {
        k: [Control::Next()], pending: [], entries, seen, outcome: _, reason,
    } => { k: [], outcome: "rejected" };
}

#[k::function(partial)]
fn SignatureDiagnostics(module: k::Term<string::String>, issues: k::Term<List<SignatureIssue>>) -> k::Term<List<ModuleDiagnostic>>;

k::equations! {
    for SignatureDiagnostics;
    next_signature_diagnostic: (module, [SignatureError::Rejected(name, reason), rest @ ..]) =>
        list::concat(list::item(Diagnostic::Signature(module, name, reason)), SignatureDiagnostics(module, rest));
    no_signature_diagnostics: (_, []) => [];
}

#[k::function(total, internal)]
pub fn BodyDiagnostic(module: k::Term<string::String>, problem: k::Term<crate::types::CheckProblem>) -> k::Term<ModuleDiagnostic>;

k::equations! {
    for BodyDiagnostic;
    located_body_diagnostic: (module, crate::types::Problem::At(problem, origin)) =>
        Diagnostic::At(BodyDiagnostic(module, problem), origin);
    argument_mismatch_diagnostic: (module, crate::types::Problem::ArgumentMismatch(callee, position)) =>
        Diagnostic::ArgumentMismatch(module, callee, position);
    abi_method_arity_diagnostic: (module, crate::types::Problem::AbiMethodArity(abi, method, expected, found)) =>
        Diagnostic::AbiMethodArity(module, abi, method, expected, found);
    abi_method_return_diagnostic: (module, crate::types::Problem::AbiMethodReturn(abi, method)) =>
        Diagnostic::AbiMethodReturn(module, abi, method);
    name_resolution_diagnostic: (module, crate::types::Problem::UnknownNamespace(name)) =>
        Diagnostic::UnknownNamespace(module, name);
    #[k::equation(owise)]
    body_reason_diagnostic: (module, problem) => Diagnostic::Body(module, crate::types::ProblemReason(problem));
}

#[k::function(total, internal)]
pub fn FirstModuleDiagnostic(
    previous: k::Term<string::String>, current: k::Term<ModuleDiagnostic>, next: k::Term<ModuleDiagnostic>,
) -> k::Term<ModuleDiagnostic> {
    if string::eq(previous, "") { next } else { current }
}

#[k::function(total, internal)]
pub fn LinkOutcome(reason: k::Term<string::String>) -> k::Term<string::String> {
    NamedWitOutcome(reason)
}

#[k::function(total, internal)]
pub fn RecoverableImportIssue(issue: k::Term<ModuleLinkIssue>) -> k::Term<Bool>;

k::equations! {
    for RecoverableImportIssue;
    missing_source_export: (LinkIssue::UnknownImportName(_)) => true;
    missing_wit_export: (LinkIssue::UnknownWitImportName(_)) => true;
    duplicate_source_namespace: (LinkIssue::NamespaceAlreadyDefined(_)) => true;
    duplicate_source_binding: (LinkIssue::ImportBindingAlreadyDefined(_)) => true;
    duplicate_source_type: (LinkIssue::TypeAlreadyDefined(_)) => true;
    #[k::equation(owise)]
    stop_for_unavailable_graph_data: (_) => false;
}

#[k::function(partial, internal)]
pub fn PublishWasmExports(
    artifact: k::Term<string::String>, exports: k::Term<List<WasmExport>>,
    published: k::Term<ModuleDeclarations>,
) -> k::Term<ModuleDeclarations>;

k::equations! {
    for PublishWasmExports;
    next_wasm_export: (artifact, [WasmFunction::Export(name, local, parameters, result), rest @ ..], Published::Exports(bindings, names)) =>
        PublishWasmExports(artifact, rest, Published::Exports(
            map::update(bindings, local, BoundName::Bound(BindingPlace::Function(Callee::Wasm(artifact, name), parameters), Expected::Fixed(result), false)),
            list::concat(names, list::item(local))));
    all_wasm_exports: (_, [], published) => published;
}

#[k::function(total, internal)]
pub fn PublishModule(
    id: k::Term<string::String>,
    program: k::Term<TypedProgram>,
    edges: k::Term<Map<string::String, string::String>>,
    bindings: k::Term<List<CheckedImport>>,
) -> k::Term<TypedModule> {
    if list::size(bindings) == 0 {
        CheckedModule::Module(id, program, edges)
    } else {
        CheckedModule::Linked(id, program, edges, bindings)
    }
}

#[k::end(finished)]
#[k::requires(string::eq(outcome, "completed"))]
pub fn complete(
    outcome: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), .. }: CheckGraph,
) {
}

#[k::end(refused)]
#[k::requires(string::eq(outcome, "rejected"))]
pub fn reject(
    outcome: k::Term<string::String>,
    reason: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), reason: k::configuration::Cell(reason), .. }: CheckGraph,
) -> k::Term<string::String> {
    reason
}

#[k::end(refused)]
#[k::requires(string::eq(outcome, "unsupported"))]
pub fn unsupported(
    outcome: k::Term<string::String>,
    reason: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), reason: k::configuration::Cell(reason), .. }: CheckGraph,
) -> k::Term<string::String> {
    reason
}

#[k::function(partial, internal)]
pub fn CheckModuleDeclaration(
    declaration: k::Term<SourceDeclaration>,
    abis: k::Term<Map<string::String, AbiSignatures>>,
    runtime: k::Term<Map<BindingName, Binding>>,
    catalog: k::Term<Map<string::String, HostSignature>>,
    imports: k::Term<Map<string::String, string::String>>,
    seen: k::Term<Set<string::String>>,
    types: k::Term<Map<string::String, ValueType>>,
) -> k::Term<DefinitionResult>;

#[k::function(total, internal)]
pub fn CheckDependency(
    path: k::Term<string::String>,
    target: k::Term<string::String>,
    seen: k::Term<Set<string::String>>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for CheckModuleDeclaration;
    wit_namespace_definition: (ModuleDeclaration::ImportWitInterfaceNamespace(alias, namespace, package, interface),
        _, _, catalog, _, _, _) =>
        DeclarationCheck::Ready(Definition::HostImports(TypedWitNamespaceImports(IdentifierText(alias),
            WitInterfaceMembers(WitInterface(namespace, package, interface), catalog))));
    #[k::requires(map::in_keys(path, imports))]
    resolved_dependency: (ModuleDeclaration::ImportDependency(path), _, _, _, imports, seen, _) =>
        CheckDependency(path, map::get(imports, path), seen);
    #[k::requires(!map::in_keys(path, imports))]
    unresolved_dependency: (ModuleDeclaration::ImportDependency(path), _, _, _, imports, _, _) =>
        DeclarationCheck::Rejected("unresolved-module-import");
    #[k::requires(map::in_keys(path, imports))]
    resolved_named_import: (ModuleDeclaration::ImportNames(_, path), _, _, _, imports, seen, _) =>
        CheckDependency(path, map::get(imports, path), seen);
    #[k::requires(!map::in_keys(path, imports))]
    unresolved_named_import: (ModuleDeclaration::ImportNames(_, path), _, _, _, imports, _, _) =>
        DeclarationCheck::Rejected("unresolved-module-import");
    #[k::requires(map::in_keys(path, imports))]
    resolved_namespace_import: (ModuleDeclaration::ImportNamespace(_, path), _, _, _, imports, seen, _) =>
        CheckDependency(path, map::get(imports, path), seen);
    #[k::requires(!map::in_keys(path, imports))]
    unresolved_namespace_import: (ModuleDeclaration::ImportNamespace(_, path), _, _, _, imports, _, _) =>
        DeclarationCheck::Rejected("unresolved-module-import");
    #[k::equation(owise)]
    check_declaration: (declaration, abis, runtime, catalog, _, _, types) => CheckDeclaration(declaration, abis, runtime, catalog, types);
}

k::equations! {
    for CheckDependency;
    #[k::requires(set::contains(target, seen))]
    resolved_path: (path, target, seen) => DeclarationCheck::Ready(Definition::PathDependency(path, target));
    #[k::requires(!set::contains(target, seen))]
    dependency_not_available: (_, target, seen) => DeclarationCheck::Rejected("module-dependency-order");
}
