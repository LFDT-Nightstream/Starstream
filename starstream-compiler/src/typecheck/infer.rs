#![allow(clippy::result_large_err)]

use core::{mem, slice};

use std::{
    cell::RefCell,
    collections::{BTreeSet, HashMap, HashSet},
    fmt::Display,
    sync::Arc,
};

use starstream_types::{
    AbiDef, AbiPart, AbiType, Arguments, DUMMY_SPAN, EffectDef, EventDef, FunctionExport,
    FunctionKind, FunctionType, GenericTypeDef, IfCondition, NameId, NameIdGen, Scheme, ScopedName,
    Span, Spanned, StaticFunction, SubstituteType, TestDef, TokenDef, TokenGlobal, TokenPart,
    TokenType, Type, TypeParam, TypeVarId, TypeVarIdGen, TypedAbiMethodDecl, TypedEffectHandler,
    TypedFunctionParam, TypedImportItem, TypedTestDef, TypedTokenDef, TypedTokenGlobal,
    TypedTokenPart, TypedUtxoDef, TypedUtxoGlobal, TypedUtxoPart, UtxoDef, UtxoGlobal, UtxoPart,
    UtxoType,
    ast::{
        BinaryOp, Block, Definition, EnumDef, EnumVariantPayload, Expr, FunctionDef, Identifier,
        ImportItems, ImportSource, IntegerLiteral, Literal, Pattern, Program, Statement, StructDef,
        TypeAnnotation, UnaryOp,
    },
    typed_ast::{
        TypedAbiDef, TypedBlock, TypedDefinition, TypedEnumDef, TypedExpr, TypedExprKind,
        TypedFunctionDef, TypedIfCondition, TypedImportDef, TypedMatchArm, TypedPattern,
        TypedProgram, TypedStatement, TypedStructDef, TypedStructFieldInitializer,
        TypedStructPatternField,
    },
    types::{EnumType, EnumVariantKind, EnumVariantType, IntWidth, RecordFieldType, RecordType},
};

use super::{
    builtins::BuiltinRegistry,
    env::*,
    errors::{ConditionContext, EnumPayloadKind, TypeError, TypeErrorKind},
    tree::InferenceTree,
    warnings::{TypeWarning, TypeWarningKind},
};
use crate::{
    ModuleId, formatter,
    import_wasm::{TypedWasmModule, import_wasm},
    module_graph::ModuleContents,
    pointer_map::PointerMap,
};

/// Optional settings that control type-checker behavior.
#[derive(Clone, Debug, Default)]
pub struct TypecheckOptions {
    pub capture_traces: bool,
}

/// Successful type-checking result holding the typed AST and any inference traces.
#[derive(Debug)]
pub struct TypecheckSuccess {
    pub program: TypedProgram,
    pub traces: Vec<InferenceTree>,
    pub generic_types: HashMap<String, GenericTypeDef>,
    pub warnings: Vec<TypeWarning>,
}

impl TypecheckSuccess {
    pub fn display_traces(&self) -> impl Display {
        std::fmt::from_fn(|f| {
            for (index, tree) in self.traces.iter().enumerate() {
                if index > 0 {
                    f.write_str("\n")?;
                }
                tree.fmt(f)?;
            }
            Ok(())
        })
    }
}

/// Failed type-checking result preserving both errors and any warnings collected
/// prior to the failure.
#[derive(Debug)]
pub struct TypecheckFailure {
    pub errors: Vec<TypeError>,
    pub warnings: Vec<TypeWarning>,
}

/// Run Hindley–Milner style inference over the parsed program and return the
/// typed AST along with optional tracing information.
pub fn typecheck_program(
    program: &Program,
    options: TypecheckOptions,
) -> Result<TypecheckSuccess, TypecheckFailure> {
    let mut inferencer = Inferencer::new(options.capture_traces);
    let mut env = TypeEnv::new();

    // Pass 1: register imports
    env.root
        .import_all_from(inferencer.builtins.prelude())
        .unwrap();
    if let Err(error) =
        inferencer.register_imports(&mut env, &program.definitions, &Default::default())
    {
        return Err(TypecheckFailure {
            errors: vec![error],
            warnings: inferencer.warnings,
        });
    }

    // Pass 2: process definitions
    let (mut program, traces) = match inferencer.process_definitions(&mut env, &program.definitions)
    {
        Ok(x) => x,
        Err(errors) => {
            return Err(TypecheckFailure {
                errors,
                warnings: inferencer.warnings,
            });
        }
    };

    inferencer.apply_substitutions_program(&mut program);

    let traces = if options.capture_traces {
        traces
    } else {
        Vec::new()
    };

    let generic_types = Inferencer::build_generic_type_defs(inferencer.builtins.prelude());
    let warnings = inferencer.warnings;

    Ok(TypecheckSuccess {
        program,
        traces,
        generic_types,
        warnings,
    })
}

/// One typechecked module within a `TypedModuleGraph`.
#[derive(Debug)]
pub struct TypedModule {
    pub id: ModuleId,
    pub abs_path: std::path::PathBuf,
    pub source: Arc<str>,
    pub contents: TypedModuleContents,
    pub edges: Vec<ModuleId>,
    /// Set after the compiler visits a module, for use by its importers.
    pub export: RefCell<Option<TypedModuleExport>>,
}

#[derive(Debug, Default)]
pub enum TypedModuleContents {
    #[default]
    Empty,
    Starstream(TypedProgram),
    Wasm(Box<TypedWasmModule>),
}

#[derive(Debug, Clone)]
pub struct TypedModuleExport {
    pub hash: String,
}

/// Typechecked counterpart to `ModuleGraph`. Modules are listed in `id`
/// order (matching the source graph), with `topo_order` giving the iteration
/// order callers should use for downstream passes.
#[derive(Debug)]
pub struct TypedModuleGraph {
    pub modules: Vec<TypedModule>,
    pub topo_order: Vec<ModuleId>,
    /// Module ids that declare `contract;` — i.e. codegen entries.
    pub contract_entries: BTreeSet<ModuleId>,
    pub generic_types: HashMap<String, GenericTypeDef>,
    /// Warnings collected from every module (e.g. unnecessary disclose,
    /// path-import-in-single-file). Carried even on success so callers can
    /// decide whether to render them.
    pub warnings: Vec<(ModuleId, TypeWarning)>,
    pub traces: Vec<InferenceTree>,
}

impl TypedModuleGraph {
    pub fn module(&self, id: ModuleId) -> &TypedModule {
        &self.modules[id.index()]
    }

    pub fn display_traces(&self) -> impl Display {
        std::fmt::from_fn(|f| {
            for (index, tree) in self.traces.iter().enumerate() {
                if index > 0 {
                    f.write_str("\n")?;
                }
                tree.fmt(f)?;
            }
            Ok(())
        })
    }

    /// Iterate contract entry points in topological order.
    pub fn contract_entries(&self) -> impl Iterator<Item = ModuleId> {
        self.topo_order
            .iter()
            .copied()
            .filter(|x| self.contract_entries.contains(x))
    }
}

/// Failure returned by `typecheck_modules`. Each error/warning carries the
/// module id it originated in so callers can render diagnostics against the
/// right source.
#[derive(Debug)]
pub struct TypecheckModulesFailure {
    pub errors: Vec<(ModuleId, TypeError)>,
    pub warnings: Vec<(ModuleId, TypeWarning)>,
}

/// Run inference across an entire module graph in topological order.
///
/// Path imports are resolved here: their names get inserted into the importing
/// module's environment.
pub fn typecheck_modules(
    graph: &crate::ModuleGraph,
    options: TypecheckOptions,
) -> Result<TypedModuleGraph, TypecheckModulesFailure> {
    let mut inferencer = Inferencer::new(options.capture_traces);

    // `module_exports[id]` is populated as we finish typechecking each module.
    let mut module_exports: HashMap<ModuleId, Namespace> = HashMap::new();
    let mut typed_modules: HashMap<ModuleId, TypedModuleContents> = HashMap::new();

    let mut all_errors: Vec<(ModuleId, TypeError)> = Vec::new();
    let mut warnings: Vec<(ModuleId, TypeWarning)> = Vec::new();
    let mut traces = Vec::new();

    for &module_id in graph.topo_order() {
        let module = graph.module(module_id);

        match &module.contents {
            ModuleContents::Empty => {}
            ModuleContents::Starstream(program) => {
                let mut env = TypeEnv::new();
                inferencer.typed_definitions.clear();

                // Pass 1: register imports
                env.root
                    .import_all_from(inferencer.builtins.prelude())
                    .unwrap();
                let resolved_imports = resolve_path_imports(graph, module_id, &module_exports);
                if let Err(error) =
                    inferencer.register_imports(&mut env, &program.definitions, &resolved_imports)
                {
                    all_errors.push((module_id, error));
                    warnings.extend(inferencer.warnings.drain(..).map(|w| (module_id, w)));
                    module_exports.insert(module_id, Namespace::default());
                    continue;
                }

                // Pass 2: process definitions
                let (program, program_traces) =
                    match inferencer.process_definitions(&mut env, &program.definitions) {
                        Ok(x) => x,
                        Err(errors) => {
                            // Export whatever was registered so importers can keep
                            // typechecking. Signatures are registered before any body,
                            // so a body error leaves every export intact.
                            all_errors.extend(errors.into_iter().map(|e| (module_id, e)));
                            warnings.extend(inferencer.warnings.drain(..).map(|w| (module_id, w)));
                            module_exports.insert(module_id, env.exports);
                            continue;
                        }
                    };

                typed_modules.insert(module_id, TypedModuleContents::Starstream(program));
                traces.extend(program_traces);

                // Capture this module's exports for downstream modules.
                // TODO: exclude private items.
                module_exports.insert(module_id, env.exports);
            }
            ModuleContents::Wasm(wasm) => match import_wasm(
                &mut inferencer.next_name_id,
                module
                    .abs_path
                    .file_stem()
                    .map(|s| s.to_string_lossy().into_owned())
                    .unwrap_or_else(|| "anonymous".to_string()),
                wasm,
            ) {
                Ok((namespace, module)) => {
                    module_exports.insert(module_id, namespace);
                    typed_modules.insert(module_id, TypedModuleContents::Wasm(Box::new(module)));
                }
                Err(err) => {
                    all_errors.push((
                        module_id,
                        TypeError::new(
                            TypeErrorKind::ImportWasm {
                                path: module.abs_path.clone(),
                                inner: err,
                            },
                            DUMMY_SPAN,
                        ),
                    ));
                    module_exports.insert(module_id, Namespace::default());
                }
            },
        }

        // Drain warnings emitted during this module's pass.
        warnings.extend(inferencer.warnings.drain(..).map(|w| (module_id, w)));
    }

    // B14: Reject duplicate `utxo` definitions with the same name within a
    // single contract (spanning its entry module and any non-`contract;`
    // helper modules reachable from it). Separate `contract;` entries are
    // distinct contracts and may each define a UTXO with the same name.
    let contract_entry_set: BTreeSet<ModuleId> = graph.contract_entries().iter().copied().collect();
    let mut reported_utxo_dups: HashSet<(ModuleId, Span)> = HashSet::new();
    for &entry in graph.contract_entries() {
        let mut reachable = BTreeSet::new();
        reachable.insert(entry);
        let mut stack = vec![entry];
        while let Some(id) = stack.pop() {
            for edge in graph.edges_of(id) {
                if !contract_entry_set.contains(&edge.target) && reachable.insert(edge.target) {
                    stack.push(edge.target);
                }
            }
        }

        let mut seen_utxos: HashMap<&str, Span> = HashMap::new();
        for &mod_id in graph.topo_order() {
            if !reachable.contains(&mod_id) {
                continue;
            }
            let Some(TypedModuleContents::Starstream(program)) = typed_modules.get(&mod_id) else {
                continue;
            };
            for def in &program.definitions {
                if let TypedDefinition::Utxo(utxo) = def {
                    if let Some(&first_span) = seen_utxos.get(utxo.name.as_str()) {
                        if reported_utxo_dups.insert((mod_id, utxo.name.span())) {
                            all_errors.push((
                                mod_id,
                                TypeError::new(
                                    TypeErrorKind::TypeAlreadyDefined {
                                        name: utxo.name.to_string(),
                                    },
                                    utxo.name.span(),
                                )
                                .with_primary_message("duplicate `utxo` in the same contract")
                                .with_secondary(first_span, "first defined in this contract here"),
                            ));
                        }
                    } else {
                        seen_utxos.insert(utxo.name.as_str(), utxo.name.span());
                    }
                }
            }
        }
    }

    // A label can point into a different module than the one its diagnostic
    // is reported in, such as an imported function's parameter. Give those
    // labels their own module's source so they render against the right file.
    let warnings: Vec<_> = warnings
        .into_iter()
        .map(|(id, w)| (id, w.relocate_foreign_labels(id, |m| graph.source(m))))
        .collect();
    let all_errors: Vec<_> = all_errors
        .into_iter()
        .map(|(id, e)| (id, e.relocate_foreign_labels(id, |m| graph.source(m))))
        .collect();

    if !all_errors.is_empty() {
        return Err(TypecheckModulesFailure {
            errors: all_errors,
            warnings,
        });
    }

    // Apply substitutions per module.
    for typed_program in typed_modules.values_mut() {
        if let TypedModuleContents::Starstream(typed_program) = typed_program {
            inferencer.apply_substitutions_program(typed_program);
        }
    }

    let generic_types = Inferencer::build_generic_type_defs(inferencer.builtins.prelude());

    let mut modules: Vec<TypedModule> = Vec::with_capacity(graph.modules().len());
    for source_module in graph.modules() {
        let typed_program = typed_modules.remove(&source_module.id).unwrap_or_default();
        modules.push(TypedModule {
            id: source_module.id,
            abs_path: source_module.abs_path.clone(),
            source: source_module.source.clone(),
            contents: typed_program,
            edges: graph
                .edges_of(source_module.id)
                .iter()
                .map(|e| e.target)
                .collect(),
            export: Default::default(),
        });
    }

    Ok(TypedModuleGraph {
        modules,
        topo_order: graph.topo_order().to_vec(),
        contract_entries: graph.contract_entries().iter().copied().collect(),
        generic_types,
        warnings,
        traces,
    })
}

/// Resolution work for the `Definition::Import { from: Path(...) }` items in a
/// single module: produces the typed import nodes (indexed by their position
/// in the module's `definitions`) and inserts the imported names into the
/// importer's `env` / `namespaces` so subsequent inference can resolve them.
fn resolve_path_imports<'g>(
    graph: &crate::ModuleGraph,
    importer: ModuleId,
    module_exports: &'g HashMap<ModuleId, Namespace>,
) -> HashMap<usize, (&'g Namespace, ModuleId)> {
    let mut result = HashMap::new();

    for edge in graph.edges_of(importer) {
        let target_id = edge.target;
        let Some(target_exports) = module_exports.get(&target_id) else {
            // Topological order should ensure deps are processed first.
            unreachable!();
        };
        result.insert(edge.def_index, (target_exports, target_id));
    }

    result
}

/// An integer literal whose type is not known yet, kept so `settle_int_vars`
/// can check that its value fits once it is.
#[derive(Clone)]
struct PendingIntLiteral {
    literal: IntegerLiteral,
    /// Written as `-literal`, so `-128` fits `i8` even though `128` doesn't.
    negated: bool,
    span: Span,
}

impl PendingIntLiteral {
    fn new(literal: IntegerLiteral, span: Span) -> Self {
        Self {
            literal,
            negated: false,
            span,
        }
    }

    /// `None` when the digits overflow `i128`.
    fn value(&self) -> Option<i128> {
        let value = self.literal.value()?;
        Some(if self.negated { -value } else { value })
    }
}

impl std::fmt::Display for PendingIntLiteral {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        if self.negated {
            write!(f, "-")?;
        }
        write!(f, "{}", self.literal)
    }
}

/// Whether a value of this type is or holds a value of a type that `f` matches.
fn holds(ty: &Type, f: &dyn Fn(&Type) -> bool) -> bool {
    if f(ty) {
        return true;
    }
    match ty {
        Type::Tuple(types) => types.iter().any(|ty| holds(ty, f)),
        Type::Record(record) => record.fields.iter().any(|field| holds(&field.ty, f)),
        Type::Enum(enum_) => {
            enum_.type_args.iter().any(|ty| holds(ty, f))
                || enum_.variants.iter().any(|variant| match &variant.kind {
                    EnumVariantKind::Unit => false,
                    EnumVariantKind::Tuple(types) => types.iter().any(|ty| holds(ty, f)),
                    EnumVariantKind::Struct(fields) => {
                        fields.iter().any(|field| holds(&field.ty, f))
                    }
                })
        }
        Type::UtxoAny
        | Type::Utxo(..)
        | Type::TokenAny
        | Type::Token(..)
        | Type::Abi(..)
        | Type::Var(..)
        | Type::Int(..)
        | Type::Bool
        | Type::Unit
        | Type::Function(_) => false,
    }
}

/// Whether a value of this type is or holds a UTXO or token handle.
fn has_handle(ty: &Type) -> bool {
    holds(ty, &|ty| {
        matches!(
            ty,
            Type::UtxoAny | Type::Utxo(..) | Type::TokenAny | Type::Token(..) | Type::Abi(..)
        )
    })
}

/// Internal stateful helper that owns the substitution map and generates fresh
/// type variables while walking the AST.
struct Inferencer {
    // Options
    capture_traces: bool,

    // Outputs
    warnings: Vec<TypeWarning>,

    // Type var tracking
    next_type_var: TypeVarIdGen,
    subst: HashMap<TypeVarId, Type>,
    /// Type variables constrained to integer types (from polymorphic integer literals).
    int_vars: HashSet<TypeVarId>,
    /// Tracks the literal value associated with each integer type variable for range checking.
    int_literal_values: HashMap<TypeVarId, PendingIntLiteral>,
    /// Integer type variables negated before their type was known, checked for
    /// signedness at the end of the body.
    negated_int_vars: Vec<(TypeVarId, Span)>,

    /// Builtin package registry for `import`s, and the prelude.
    builtins: BuiltinRegistry,

    /// Name ID assignment.
    next_name_id: NameIdGen,
    function_names: PointerMap<NameId>,
    typed_definitions: PointerMap<TypedDefinition>,

    /// Linear single-call trackers for `if x is Abi` narrowed handles, keyed by narrow ID.
    next_abi_narrow_id: u64,
    abi_call_trackers: HashMap<u64, AbiCallTracker>,

    /// Declaration spans of the borrowed holder of the `impl Token` hook being
    /// inferred, including its narrowed bindings.
    borrowed_holders: Vec<Span>,
    /// Whether an `impl Token` hook is being inferred.
    in_token_hook: bool,
    /// Whether the expression about to be inferred is borrowed: a method
    /// receiver.
    borrowed_operand: bool,
}

/// Tracks linearity of method calls on a narrowed ABI variable.
struct AbiCallTracker {
    var_name: String,
    abi_name: String,
    decl_span: Span,
    loop_depth: usize,
    first_call_span: Option<Span>,
}

struct FunctionCtx {
    expected_return: Type,
    return_span: Span,
    /// Declaration spans for function parameters that are private (non-`pub`).
    private_param_decl_spans: Vec<Span>,
    is_coroutine: bool,
    /// Declared inside a `utxo`, where `resume` is allowed.
    in_utxo: bool,
    /// Name of the owning `utxo`, if inside one.
    owner_utxo: Option<String>,
    /// Scope depth at which this function's own parameter/local scopes begin.
    fn_scope_depth: usize,
    /// Nesting depth of enclosing `while` loops inside this function.
    loop_depth: usize,
    /// Locals live at `yield` points, re-checked after body inference once type vars settle.
    yield_live_locals: Vec<(String, Span, Type, Span)>,
}

impl Inferencer {
    /// Construct a fresh inferencer with an empty substitution environment.
    fn new(capture_traces: bool) -> Self {
        let (builtins, next_type_var, next_name_id) = BuiltinRegistry::new();
        Inferencer {
            capture_traces,
            next_type_var,
            subst: Default::default(),
            int_vars: Default::default(),
            int_literal_values: Default::default(),
            negated_int_vars: Default::default(),
            builtins,
            next_name_id,
            function_names: Default::default(),
            typed_definitions: Default::default(),
            warnings: Default::default(),
            next_abi_narrow_id: 0,
            abi_call_trackers: Default::default(),
            borrowed_holders: Default::default(),
            in_token_hook: false,
            borrowed_operand: false,
        }
    }

    fn build_generic_type_defs(ns: &Namespace) -> HashMap<String, GenericTypeDef> {
        ns.types
            .iter()
            .filter(|(_, entry)| !entry.type_params.is_empty() || entry.doc.is_some())
            .map(|(name, entry)| {
                let mut ty = entry.ty.clone();
                // Set type_args to the type param vars so display renders them
                if let Type::Enum(ref mut e) = ty {
                    Arc::make_mut(e).type_args =
                        entry.type_params.iter().map(|p| Type::Var(p.id)).collect();
                }
                (
                    name.clone(),
                    GenericTypeDef {
                        ty,
                        type_params: entry.type_params.clone(),
                        doc: entry.doc.clone(),
                        variant_docs: entry.variant_docs.clone(),
                    },
                )
            })
            .collect()
    }

    // ------------------------------------------------------------------------
    // First pass: register imports

    fn register_imports(
        &mut self,
        env: &mut TypeEnv,
        definitions: &[Spanned<Definition>],
        resolved: &HashMap<usize, (&Namespace, ModuleId)>,
    ) -> Result<(), TypeError> {
        for (i, def) in definitions.iter().enumerate() {
            if let Definition::Import(import) = &def.node {
                // Resolve the namespace we're importing from.
                let source = &import.from.to_string();
                let (namespace, module) = match (resolved.get(&i), &import.from) {
                    (Some((ns, module)), _) => {
                        // Preresolved import. Common case for path imports which come
                        // from the module graph.
                        (*ns, Some(*module))
                    }
                    (
                        None,
                        ImportSource::Wit {
                            namespace,
                            package,
                            interface,
                        },
                    ) => {
                        // WIT import.
                        (
                            self.builtins.get_as_namespace(
                                namespace,
                                package,
                                interface.as_ref(),
                            )?,
                            None,
                        )
                    }
                    (None, ImportSource::Path(path)) => {
                        // Non-preresolved path import, usually leftover from
                        // the single-file so emit a warning explaining why
                        // the names aren't available.
                        self.warnings.push(TypeWarning::new(
                            TypeWarningKind::PathImportNotResolved {
                                path: path.value.clone(),
                            },
                            path.span,
                        ));
                        continue;
                    }
                };

                // Actually import the items.
                let mut typed_items: Vec<TypedImportItem>;
                match &import.items {
                    ImportItems::Named(items) => {
                        typed_items = Vec::with_capacity(items.len());
                        for item in items {
                            env.root.import_name_from(
                                &item.local,
                                namespace,
                                item.imported.as_str(),
                                source,
                            )?;

                            if let Some(ci) = namespace.constants.get(item.imported.as_str()) {
                                typed_items.push(TypedImportItem {
                                    imported: item.imported.clone(),
                                    local: item.local.clone(),
                                    ty: ci.ty.clone(),
                                });
                            }
                            if let Some(ty) = namespace.types.get(item.imported.as_str()) {
                                typed_items.push(TypedImportItem {
                                    imported: item.imported.clone(),
                                    local: item.local.clone(),
                                    ty: ty.ty.clone(),
                                })
                            }
                        }
                    }
                    ImportItems::Namespace(name) => {
                        env.root.import_as_namespace(name, namespace)?;

                        typed_items = namespace
                            .constants
                            .iter()
                            .map(|(k, ci)| TypedImportItem {
                                imported: Identifier::new(k.clone(), name.span),
                                local: Identifier::new(k.clone(), name.span),
                                ty: ci.ty.clone(),
                            })
                            .collect();
                    }
                }

                // Memorize the [TypedImportItem]s for later.
                self.typed_definitions.insert(
                    &def.node,
                    TypedDefinition::Import(TypedImportDef {
                        span: def.span,
                        items: typed_items,
                        from: import.from.clone(),
                        module,
                    }),
                );
            }
        }
        Ok(())
    }

    // ------------------------------------------------------------------------
    // Second pass: register definition names, mainly type names

    fn process_definitions(
        &mut self,
        env: &mut TypeEnv,
        definitions: &[Spanned<Definition>],
    ) -> Result<(TypedProgram, Vec<InferenceTree>), Vec<TypeError>> {
        let mut traces = Vec::with_capacity(definitions.len());
        let mut errors = Vec::new();

        // TODO: Allow types to refer to later types by splitting this into three passes:
        // 1. Preregister everything by name as a type var.
        // 2. Register struct, enum, and ABI definitions (they only need each other's names).
        // 3. Register function, utxo, and token definitions (they need to know ABI innards).

        // Register definitions.
        for definition in definitions {
            match &definition.node {
                Definition::Contract => {
                    self.typed_definitions
                        .insert(&definition.node, TypedDefinition::Contract);
                }
                Definition::Import(_) => {}
                Definition::Struct(def) => match self.register_struct(env, def) {
                    Ok(def2) => {
                        self.typed_definitions
                            .insert(&definition.node, TypedDefinition::Struct(def2));
                    }
                    Err(e) => errors.push(e),
                },
                Definition::Enum(def) => match self.register_enum(env, def) {
                    Ok(def2) => {
                        self.typed_definitions
                            .insert(&definition.node, TypedDefinition::Enum(def2));
                    }
                    Err(e) => errors.push(e),
                },
                Definition::Abi(def) => match self.register_abi(env, def) {
                    Ok(def2) => {
                        self.typed_definitions
                            .insert(&definition.node, TypedDefinition::Abi(def2));
                    }
                    Err(e) => errors.push(e),
                },
                Definition::Utxo(def) => errors.extend(self.register_utxo(env, def).err()),
                Definition::Token(def) => errors.extend(self.register_token(env, def).err()),
                Definition::Function(def) => errors.extend(self.register_function(env, def).err()),
                Definition::Test(_) => {}
            }
        }

        // Bodies require successfully registered signatures and UTXO types.
        if !errors.is_empty() {
            return Err(errors);
        }

        // Typecheck function bodies.
        for definition in definitions {
            match &definition.node {
                Definition::Contract => {}
                Definition::Import(_) => {}
                Definition::Struct(_) => {}
                Definition::Enum(_) => {}
                Definition::Abi(_) => {}
                Definition::Utxo(def) => match self.infer_utxo(env, def) {
                    Ok((def2, trace)) => {
                        self.typed_definitions
                            .insert(&definition.node, TypedDefinition::Utxo(def2));
                        traces.push(trace);
                    }
                    Err(e) => errors.push(e),
                },
                Definition::Token(def) => match self.infer_token(env, def) {
                    Ok((def2, trace)) => {
                        self.typed_definitions
                            .insert(&definition.node, TypedDefinition::Token(def2));
                        traces.push(trace);
                    }
                    Err(e) => errors.push(e),
                },
                Definition::Function(def) => match self.infer_function(env, def, false, None) {
                    Ok((def2, trace)) => {
                        self.typed_definitions
                            .insert(&definition.node, TypedDefinition::Function(def2));
                        traces.push(trace);
                    }
                    Err(e) => errors.push(e),
                },
                Definition::Test(def) => match self.infer_test(env, def) {
                    Ok((def2, trace)) => {
                        self.typed_definitions
                            .insert(&definition.node, TypedDefinition::Test(def2));
                        traces.push(trace);
                    }
                    Err(e) => errors.push(e),
                },
            }
        }

        if !errors.is_empty() {
            return Err(errors);
        }

        // Collect typed AST.
        let mut typed_definitions = Vec::with_capacity(definitions.len());
        for definition in definitions {
            match self.typed_definitions.remove(&definition.node) {
                Some(def) => typed_definitions.push(def),
                None => panic!("missing TypedDefinition for {:?}", definition.node),
            }
        }
        assert!(
            self.typed_definitions.is_empty(),
            "No errors, but typed definition was unused: {:#?}",
            self.typed_definitions
        );

        Ok((
            TypedProgram {
                definitions: typed_definitions,
            },
            traces,
        ))
    }

    fn register_struct(
        &mut self,
        env: &mut TypeEnv,
        def: &StructDef,
    ) -> Result<TypedStructDef, TypeError> {
        let mut seen = HashMap::new();
        let mut fields = Vec::with_capacity(def.fields.len());
        for field in &def.fields {
            if let Some(previous_span) = seen.get(&field.name.name) {
                return Err(TypeError::new(
                    TypeErrorKind::DuplicateStructField {
                        struct_name: def.name.name.clone(),
                        field_name: field.name.name.clone(),
                    },
                    field.name.span(),
                )
                .with_primary_message("duplicate")
                .with_secondary(*previous_span, "first defined here"));
            }
            seen.insert(field.name.name.clone(), field.name.span());
            let ty = self.type_from_annotation(env, &field.ty)?;
            fields.push(RecordFieldType {
                name: field.name.clone(),
                ty,
            });
        }
        let record_ty = Arc::new(RecordType {
            name: def.name.clone(),
            fields,
        });
        let ty = Type::from(record_ty.clone());
        env.define_type(
            &def.name,
            TypeEntry {
                ty: ty.clone(),
                span: def.name.span(),
                type_params: vec![],
                doc: None,
                variant_docs: HashMap::new(),
            },
        )?;
        env.define_struct_constructor(
            &def.name,
            StructConstructor {
                span: def.name.span,
                ty,
                type_params: vec![],
                enum_variant: 0,
            },
        )?;
        Ok(TypedStructDef { ty: record_ty })
    }

    fn register_enum(
        &mut self,
        env: &mut TypeEnv,
        def: &EnumDef,
    ) -> Result<TypedEnumDef, TypeError> {
        let mut seen = HashMap::new();
        let mut variants = Vec::with_capacity(def.variants.len());
        for variant in &def.variants {
            if let Some(previous_span) = seen.get(&variant.name.name) {
                return Err(TypeError::new(
                    TypeErrorKind::DuplicateEnumVariant {
                        enum_name: def.name.name.clone(),
                        variant_name: variant.name.name.clone(),
                    },
                    variant.name.span(),
                )
                .with_primary_message("duplicate")
                .with_secondary(*previous_span, "first defined here"));
            }
            seen.insert(variant.name.name.clone(), variant.name.span());
            let kind = match &variant.payload {
                EnumVariantPayload::Unit => EnumVariantKind::Unit,
                EnumVariantPayload::Tuple(items) => {
                    let mut payload = Vec::with_capacity(items.len());
                    for ty in items {
                        payload.push(self.type_from_annotation(env, ty)?);
                    }
                    EnumVariantKind::Tuple(payload)
                }
                EnumVariantPayload::Struct(fields) => {
                    let mut seen_fields = HashMap::new();
                    let mut payload = Vec::with_capacity(fields.len());
                    for field in fields {
                        if let Some(previous_span) = seen_fields.get(&field.name.name) {
                            return Err(TypeError::new(
                                TypeErrorKind::DuplicateStructField {
                                    struct_name: format!(
                                        "{}::{}",
                                        def.name.name, variant.name.name
                                    ),
                                    field_name: field.name.name.clone(),
                                },
                                field.name.span(),
                            )
                            .with_primary_message("duplicate")
                            .with_secondary(*previous_span, "first defined here"));
                        }
                        seen_fields.insert(field.name.name.clone(), field.name.span());
                        let ty = self.type_from_annotation(env, &field.ty)?;
                        payload.push(RecordFieldType {
                            name: field.name.clone(),
                            ty,
                        });
                    }
                    EnumVariantKind::Struct(payload)
                }
            };

            variants.push(EnumVariantType {
                name: variant.name.clone(),
                kind,
            });
        }

        let enum_type = Arc::new(EnumType {
            name: def.name.clone(),
            variants,
            type_args: vec![],
        });
        let ty = Type::from(enum_type.clone());
        env.define_type(
            &def.name,
            TypeEntry {
                ty: ty.clone(),
                span: def.name.span(),
                type_params: vec![],
                doc: None,
                variant_docs: HashMap::new(),
            },
        )?;

        let mut ns = Namespace::default();
        for (i, (variant, base)) in enum_type.variants.iter().zip(&def.variants).enumerate() {
            match &variant.kind {
                EnumVariantKind::Unit => {
                    // Unit variants are constants
                    ns.insert_constant(
                        &base.name,
                        ConstantInfo {
                            span: base.span,
                            ty: ty.clone(),
                            type_params: vec![],
                            variant: i,
                        },
                    )?;
                }
                EnumVariantKind::Tuple(params) => {
                    // Tuple variants are functions
                    ns.insert_constant(
                        &base.name,
                        ConstantInfo::new(
                            base.span,
                            Type::from(FunctionType {
                                kind: FunctionKind::Normal,
                                name_span: DUMMY_SPAN,
                                params: TypedFunctionParam::from_types(params),
                                result: ty.clone(),
                                callee: Some(StaticFunction::Constructor { variant: i }),
                            }),
                        ),
                    )?;
                }
                EnumVariantKind::Struct(_fields) => {
                    // Struct variants are constructors
                    ns.insert_struct_constructor(
                        &base.name,
                        StructConstructor {
                            span: base.span,
                            ty: ty.clone(),
                            type_params: vec![],
                            enum_variant: i,
                        },
                    )?;
                }
            }
        }
        env.define_namespace(&def.name, ns)?;

        Ok(TypedEnumDef { ty: enum_type })
    }

    fn register_abi(&mut self, env: &mut TypeEnv, def: &AbiDef) -> Result<TypedAbiDef, TypeError> {
        if def.name.name == "Token" {
            return Err(TypeError::new(
                TypeErrorKind::ReservedAbiName {
                    name: def.name.name.clone(),
                },
                def.name.span(),
            ));
        }

        let mut functions = Vec::new();
        let mut methods = Vec::new();
        for part in &def.parts {
            match part {
                AbiPart::Event(event) => functions.push(self.register_event(env, event)?),
                AbiPart::Effect(effect) => functions.push(self.register_effect(env, effect)?),
                AbiPart::FnDecl(method) => {
                    self.check_method_name(&method.name)?;
                    Self::check_unique_params(
                        "ABI method",
                        &format!("{}::{}", def.name, method.name),
                        &method.params,
                    )?;
                    let return_type = match &method.return_type {
                        Some(ann) => self.type_from_annotation(env, ann)?,
                        None => Type::Unit,
                    };
                    let id = self.next_name_id.fresh();
                    self.function_names.insert(method, id);
                    let ty = Arc::new(FunctionType {
                        kind: FunctionKind::Normal,
                        name_span: method.name.span,
                        params: method
                            .params
                            .iter()
                            .map(|p| {
                                Ok(TypedFunctionParam {
                                    ty: self.type_from_annotation(env, &p.ty)?,
                                    public: p.public,
                                    name: p.name.clone(),
                                    ty_span: p.ty.name_span(),
                                })
                            })
                            .collect::<Result<Vec<_>, _>>()?,
                        result: return_type,
                        callee: Some(StaticFunction::Named(id)),
                    });
                    let m = TypedAbiMethodDecl {
                        name: method.name.clone(),
                        id,
                        ty,
                    };
                    functions.push(m.clone());
                    methods.push(m);
                }
            }
        }
        let abi_ty = Arc::new(AbiType {
            name: def.name.clone(),
            methods,
        });
        env.define_type(&def.name, TypeEntry::from(Type::Abi(abi_ty.clone())))?;
        Ok(TypedAbiDef {
            ty: abi_ty,
            functions,
        })
    }

    fn register_event(
        &mut self,
        env: &mut TypeEnv,
        event: &EventDef,
    ) -> Result<TypedAbiMethodDecl, TypeError> {
        Self::check_unique_params("event", event.name.as_str(), &event.params)?;
        let mut params = Vec::with_capacity(event.params.len());
        for param in &event.params {
            let ty = self.type_from_annotation(env, &param.ty)?;
            if has_handle(&ty) {
                return Err(TypeError::new(
                    TypeErrorKind::EventHandleParam {
                        event: event.name.to_string(),
                        param: param.name.to_string(),
                    },
                    param.ty.name_span(),
                ));
            }
            params.push(TypedFunctionParam {
                ty,
                // NB: event parameters are always public
                public: true,
                name: param.name.clone(),
                ty_span: param.ty.name_span(),
            });
        }
        let id = self.next_name_id.fresh();
        self.function_names.insert(event, id);
        let func_ty = Arc::new(FunctionType {
            kind: FunctionKind::Emit,
            name_span: event.name.span,
            params,
            result: Type::Unit,
            callee: Some(StaticFunction::Named(id)),
        });
        env.define_constant(
            &event.name,
            ConstantInfo::new(event.name.span, Type::from(func_ty.clone())),
        )?;
        Ok(TypedAbiMethodDecl {
            name: event.name.clone(),
            id,
            ty: func_ty,
        })
    }

    fn register_effect(
        &mut self,
        env: &mut TypeEnv,
        effect: &EffectDef,
    ) -> Result<TypedAbiMethodDecl, TypeError> {
        Self::check_unique_params("effect", effect.name.as_str(), &effect.params)?;
        let mut params = Vec::with_capacity(effect.params.len());
        for param in &effect.params {
            params.push(TypedFunctionParam {
                ty: self.type_from_annotation(env, &param.ty)?,
                public: param.public,
                name: param.name.clone(),
                ty_span: param.ty.name_span(),
            });
        }
        let return_type = match &effect.return_type {
            Some(ann) => self.type_from_annotation(env, ann)?,
            None => Type::Unit,
        };
        let id = self.next_name_id.fresh();
        self.function_names.insert(effect, id);
        let func_ty = Arc::new(FunctionType {
            kind: FunctionKind::Raise,
            name_span: effect.name.span,
            params,
            result: return_type,
            callee: Some(StaticFunction::Named(id)),
        });
        env.define_constant(
            &effect.name,
            ConstantInfo::new(effect.name.span, Type::from(func_ty.clone())),
        )?;
        Ok(TypedAbiMethodDecl {
            name: effect.name.clone(),
            id,
            ty: func_ty,
        })
    }

    fn register_utxo(&mut self, env: &mut TypeEnv, def: &UtxoDef) -> Result<(), TypeError> {
        let mut yields = Vec::new();
        let mut possible_abis = Vec::new();
        for part in &def.parts {
            match part {
                UtxoPart::Function(def) => {
                    if def.export == Some(FunctionExport::UtxoPublic) {
                        self.check_method_name(&def.name)?;
                    }
                    Self::collect_yields(&mut yields, &def.body);
                }
                UtxoPart::AbiImpl { abi, parts } => {
                    possible_abis.push(env.root.get_abi(abi)?.clone());
                    for part in parts {
                        self.check_method_name(&part.name)?;
                        Self::collect_yields(&mut yields, &part.body);
                    }
                }
                _ => {}
            }
        }

        let mut always_abis = Vec::new();
        if let Some((first, rest)) = yields.split_first() {
            for abi in first.iter() {
                always_abis.push(env.root.get_abi(abi)?.clone());
            }
            for &expr in rest {
                let mut abis = Vec::new();
                for abi in expr.iter() {
                    abis.push(env.root.get_abi(abi)?.clone());
                }
                always_abis.retain(|a| abis.contains(a));
            }
        }

        let public_functions = def
            .parts
            .iter()
            .filter_map(|part| match part {
                UtxoPart::Function(function)
                    if function.export == Some(FunctionExport::UtxoPublic) =>
                {
                    Some(function.as_ref())
                }
                _ => None,
            })
            .collect::<Vec<_>>();
        let mut public_methods = Vec::new();
        if !public_functions.is_empty() {
            // Public names must be unambiguous even when an explicit ABI is
            // exposed at only some yield points.
            for public in &public_functions {
                for part in &def.parts {
                    let functions: Vec<&FunctionDef> = match part {
                        UtxoPart::Function(function) => vec![function.as_ref()],
                        UtxoPart::AbiImpl { parts, .. } => parts.iter().collect(),
                        UtxoPart::Storage(_) => vec![],
                    };
                    for other in functions {
                        if !std::ptr::eq(*public, other) && public.name == other.name {
                            return Err(TypeError::new(
                                TypeErrorKind::Redeclaration {
                                    name: public.name.to_string(),
                                },
                                public.name.span,
                            )
                            .with_secondary(other.name.span, "also defined here"));
                        }
                    }
                }
            }
            for function in public_functions {
                let ty = Arc::new(self.function_def_to_type(env, function)?);
                public_methods.push(TypedAbiMethodDecl {
                    name: function.name.clone(),
                    id: *self.function_names.get(function).unwrap(),
                    ty,
                });
            }
        }

        let ty = Type::Utxo(Arc::new(UtxoType {
            name: def.name.to_string(),
            id: self.next_name_id.fresh(),
            possible_abis,
            always_abis,
            public_methods,
        }));
        env.define_type(
            &def.name,
            TypeEntry {
                ty: ty.clone(),
                span: def.name.span(),
                type_params: vec![],
                doc: None,
                variant_docs: HashMap::new(),
            },
        )?;

        let mut ns = Namespace::default();
        ns.insert_constant(
            &Identifier::new("downcast", def.name.span()),
            self.downcast_constant(
                def.name.span(),
                Type::UtxoAny,
                "Option",
                slice::from_ref(&ty),
            ),
        )?;

        for part in &def.parts {
            match part {
                UtxoPart::Function(function_def) => {
                    if let Some(FunctionExport::UtxoMain) = function_def.export {
                        let mut func_ty = self.function_def_to_type(env, function_def)?;
                        func_ty.result = ty.clone();
                        ns.insert_constant(
                            &function_def.name,
                            ConstantInfo::new(function_def.name.span, Type::from(func_ty)),
                        )
                        .map_err(|error| {
                            if function_def.name.as_str() == "downcast" {
                                error.with_help("`downcast` is reserved for the built-in downcast")
                            } else {
                                error
                            }
                        })?;
                    }
                }
                UtxoPart::Storage(_) => {}
                UtxoPart::AbiImpl { .. } => {}
            }
        }

        env.define_namespace(&def.name, ns)?;

        Ok(())
    }

    /// `Foo::downcast`, taking a `root` handle and returning the prelude type
    /// `result` applied to `args`: `Option<Foo>` for a UTXO, which borrows the
    /// root, and `Result<Foo, Token>` for a token, which moves it.
    fn downcast_constant(
        &self,
        span: Span,
        root: Type,
        result: &str,
        args: &[Type],
    ) -> ConstantInfo {
        let result = &self.builtins.prelude().types[result];
        ConstantInfo::new(
            span,
            Type::from(FunctionType {
                kind: FunctionKind::Normal,
                name_span: span,
                params: vec![TypedFunctionParam::anon("handle", root)],
                result: Self::apply_type_args(&result.ty, &result.type_params, args),
                callee: Some(StaticFunction::Downcast),
            }),
        )
    }

    /// The built-in method `name` of every UTXO handle: `attach` moves a token
    /// onto the UTXO's stack of attached tokens, `detach` pops the most
    /// recently attached one, if any.
    fn utxo_method(&self, name: &str) -> Option<Arc<FunctionType>> {
        let token = Type::from(Type::token());
        let (id, params, result) = match name {
            "attach" => (
                NameId::UTXO_ATTACH,
                vec![TypedFunctionParam::anon("token", token)],
                Type::Unit,
            ),
            "detach" => {
                let option = &self.builtins.prelude().types["Option"];
                let result = Self::apply_type_args(&option.ty, &option.type_params, &[token]);
                (NameId::UTXO_DETACH, Vec::default(), result)
            }
            _ => return None,
        };
        Some(Arc::new(FunctionType {
            kind: FunctionKind::Normal,
            name_span: DUMMY_SPAN,
            params,
            result,
            callee: Some(StaticFunction::Named(id)),
        }))
    }

    /// Reject a UTXO, ABI or token function named like a built-in UTXO method.
    fn check_method_name(&self, name: &Identifier) -> Result<(), TypeError> {
        if self.utxo_method(name.as_str()).is_none() {
            return Ok(());
        }
        Err(TypeError::new(
            TypeErrorKind::Redeclaration {
                name: name.to_string(),
            },
            name.span(),
        )
        .with_help(format!(
            "`{name}` is reserved for the built-in method of every UTXO handle"
        )))
    }

    /// A token has no method named `field`: its `attach` and `detach` hooks
    /// are called by the runtime, and a UTXO attaches and detaches tokens.
    fn token_method_not_found(token_name: &str, field: &Identifier) -> TypeError {
        let error = TypeError::new(
            TypeErrorKind::AbiMethodNotFound {
                abi_name: token_name.to_owned(),
                method_name: field.name.clone(),
            },
            field.span(),
        );
        match field.name.as_str() {
            "attach" => error.with_help("attach the token to a UTXO `u` with `u.attach(t)`"),
            "detach" => error.with_help(
                "detach the token most recently attached to a UTXO `u`, if any, with `u.detach()`",
            ),
            _ => error,
        }
    }

    fn collect_yields<'a>(dest: &mut Vec<&'a Vec<Identifier>>, block: &'a Block) {
        for stmt in &block.statements {
            match &stmt.node {
                Statement::VariableDeclaration {
                    value, else_branch, ..
                } => {
                    Self::collect_yields_expr(dest, &value.node);
                    if let Some(block) = else_branch {
                        Self::collect_yields(dest, block);
                    }
                }
                Statement::Assignment { value, .. } => {
                    Self::collect_yields_expr(dest, &value.node);
                }
                Statement::While { condition, body } => {
                    Self::collect_yields_expr(dest, &condition.node);
                    Self::collect_yields(dest, body);
                }
                Statement::Expression(spanned) => {
                    Self::collect_yields_expr(dest, &spanned.node);
                }
                Statement::Return(spanned) => {
                    if let Some(expr) = spanned {
                        Self::collect_yields_expr(dest, &expr.node);
                    }
                }
                Statement::Resume { .. } => {}
                Statement::TryWith { subject, effects } => {
                    Self::collect_yields(dest, subject);
                    for handler in effects {
                        Self::collect_yields(dest, &handler.body);
                    }
                }
            }
        }
        if let Some(tail) = &block.tail_expression {
            Self::collect_yields_expr(dest, &tail.node);
        }
    }

    fn collect_yields_expr<'a>(dest: &mut Vec<&'a Vec<Identifier>>, expr: &'a Expr) {
        match expr {
            Expr::Yield { abis } => {
                dest.push(abis);
            }
            Expr::Grouping(spanned) => Self::collect_yields_expr(dest, &spanned.node),
            Expr::ScopedName(_) => {}
            Expr::Literal(_) => {}
            Expr::Tuple(items) => {
                for each in items {
                    Self::collect_yields_expr(dest, &each.node);
                }
            }
            Expr::StructConstructor { fields, .. } => {
                for each in fields {
                    Self::collect_yields_expr(dest, &each.value.node);
                }
            }
            Expr::Emit { callee, args }
            | Expr::Raise { callee, args }
            | Expr::Runtime { callee, args }
            | Expr::Call { callee, args } => {
                Self::collect_yields_expr(dest, &callee.node);
                for each in args {
                    Self::collect_yields_expr(dest, &each.node);
                }
            }
            Expr::Error => {}
            Expr::Block(block) => Self::collect_yields(dest, block),
            Expr::If {
                branches,
                else_branch,
            } => {
                for (condition, block) in branches {
                    if let IfCondition::Bool(expr) = condition {
                        Self::collect_yields_expr(dest, &expr.node);
                    }
                    Self::collect_yields(dest, block);
                }
                if let Some(block) = else_branch {
                    Self::collect_yields(dest, block);
                }
            }
            Expr::Match { scrutinee, arms } => {
                Self::collect_yields_expr(dest, &scrutinee.node);
                for arm in arms {
                    Self::collect_yields(dest, &arm.body);
                }
            }
            Expr::FieldAccess { target, .. } => {
                Self::collect_yields_expr(dest, &target.node);
            }
            Expr::Disclose { expr } | Expr::Unary { expr, .. } => {
                Self::collect_yields_expr(dest, &expr.node);
            }
            Expr::Binary { left, right, .. } => {
                Self::collect_yields_expr(dest, &left.node);
                Self::collect_yields_expr(dest, &right.node);
            }
        }
    }

    fn register_token(&mut self, env: &mut TypeEnv, def: &TokenDef) -> Result<(), TypeError> {
        let id = self.next_name_id.fresh();

        let mut methods = Vec::new();
        for part in &def.parts {
            if let TokenPart::Function(function_def) = part
                && let Some(FunctionExport::TokenBurn) = function_def.export
            {
                self.check_method_name(&function_def.name)?;
                let ty = self.function_def_to_type(env, function_def)?;
                let Some(StaticFunction::Named(id)) = ty.callee else {
                    unreachable!()
                };
                methods.push(TypedAbiMethodDecl {
                    name: function_def.name.clone(),
                    id,
                    ty: Arc::new(ty),
                });
            }
        }

        let mut abis = Vec::new();
        for part in &def.parts {
            // Only the built-in `Token` ABI is recorded, and the runtime calls
            // its hooks; the runtime has no linking for other `impl <Abi>` blocks.
            if let TokenPart::AbiImpl { abi, .. } = part
                && abi.as_str() == "Token"
            {
                abis.push(env.root.get_abi(abi)?.clone());
            }
        }

        let ty = Type::Token(Arc::new(TokenType {
            name: def.name.to_string(),
            id,
            methods,
            abis,
        }));
        env.define_type(
            &def.name,
            TypeEntry {
                ty: ty.clone(),
                span: def.name.span(),
                type_params: vec![],
                doc: None,
                variant_docs: HashMap::new(),
            },
        )?;

        let mut ns = Namespace::default();
        ns.insert_constant(
            &Identifier::new("downcast", def.name.span()),
            self.downcast_constant(
                def.name.span(),
                Type::from(Type::token()),
                "Result",
                &[ty.clone(), Type::from(Type::token())],
            ),
        )?;

        for part in &def.parts {
            if let TokenPart::Function(function_def) = part
                && let Some(FunctionExport::TokenMint) = function_def.export
            {
                self.check_method_name(&function_def.name)?;
                let mut func_ty = self.function_def_to_type(env, function_def)?;
                func_ty.result = ty.clone();
                ns.insert_constant(
                    &function_def.name,
                    ConstantInfo::new(function_def.name.span, Type::from(func_ty)),
                )
                .map_err(|error| {
                    if function_def.name.as_str() == "downcast" {
                        error.with_help("`downcast` is reserved for the built-in downcast")
                    } else {
                        error
                    }
                })?;
            }
        }

        env.define_namespace(&def.name, ns)?;

        Ok(())
    }

    fn register_function(&mut self, env: &mut TypeEnv, def: &FunctionDef) -> Result<(), TypeError> {
        let ty = Type::Function(Arc::new(self.function_def_to_type(env, def)?));
        env.define_constant(&def.name, ConstantInfo::new(def.name.span, ty))?;
        Ok(())
    }

    // ------------------------------------------------------------------------

    fn infer_utxo(
        &mut self,
        env: &mut TypeEnv,
        def: &UtxoDef,
    ) -> Result<(TypedUtxoDef, InferenceTree), TypeError> {
        env.push_scope();

        let body_result = (|| -> Result<(Vec<TypedUtxoPart>, Vec<InferenceTree>), TypeError> {
            let mut parts = Vec::with_capacity(def.parts.len());
            let mut traces = Vec::with_capacity(def.parts.len());
            let mut seen_storage: HashMap<&str, Span> = HashMap::new();

            for part in &def.parts {
                parts.push(match part {
                    UtxoPart::Storage(vars) => {
                        let mut typed_vars = Vec::with_capacity(vars.len());
                        for var in vars {
                            if let Some(&first_span) = seen_storage.get(var.name.as_str()) {
                                return Err(TypeError::new(
                                    TypeErrorKind::DuplicateStorageField {
                                        owner_kind: "utxo",
                                        owner_name: def.name.to_string(),
                                        field_name: var.name.to_string(),
                                    },
                                    var.name.span(),
                                )
                                .with_primary_message("duplicate storage field")
                                .with_secondary(first_span, "first declared here"));
                            }
                            seen_storage.insert(var.name.as_str(), var.name.span());
                            typed_vars.push(self.infer_utxo_global(env, def.name.as_str(), var)?);
                        }
                        TypedUtxoPart::Storage(typed_vars)
                    }
                    UtxoPart::Function(function) => {
                        let is_main =
                            function.export == Some(starstream_types::FunctionExport::UtxoMain);
                        if is_main && function.return_type.is_some() {
                            return Err(TypeError::new(
                                TypeErrorKind::ReturnTypeNotAllowed,
                                function.name.span(),
                            ));
                        }
                        let (func, trace) =
                            self.infer_function(env, function, !is_main, Some(def.name.as_str()))?;
                        traces.push(trace);
                        TypedUtxoPart::Function(func.into())
                    }
                    UtxoPart::AbiImpl { abi, parts } => {
                        let span = abi.span();

                        let parts = parts
                            .iter()
                            .map(|function| {
                                let (func, trace) = self.infer_function(
                                    env,
                                    function,
                                    true,
                                    Some(def.name.as_str()),
                                )?;
                                traces.push(trace);
                                Ok(func)
                            })
                            .collect::<Result<Vec<_>, _>>()?;

                        // Assert that the signature sets match
                        let abi_info = env.root.get_abi(abi)?;
                        self.check_abi_impl(abi, abi_info, &parts)?;
                        TypedUtxoPart::AbiImpl {
                            abi: abi_info.clone(),
                            span,
                            parts,
                        }
                    }
                });
            }

            Ok((parts, traces))
        })();

        env.pop_scope();
        let (parts, traces) = body_result?;

        let Some(ty) = env.root.types.get(def.name.as_str()) else {
            unreachable!()
        };
        let Type::Utxo(utxo_ty) = &ty.ty else {
            unreachable!()
        };
        Ok((
            TypedUtxoDef {
                name: def.name.clone(),
                parts,
                ty: utxo_ty.clone(),
            },
            self.make_trace("T-Utxo", None, Some(def.name.to_string()), None, || traces),
        ))
    }

    fn infer_token(
        &mut self,
        env: &mut TypeEnv,
        def: &TokenDef,
    ) -> Result<(TypedTokenDef, InferenceTree), TypeError> {
        // Structural pre-pass: validate the shape (at least one `mint fn`,
        // exactly one `impl Token`) before inferring any bodies, so these
        // token-specific diagnostics take precedence over body-level errors
        // such as the duplicate-function clash from two `impl Token` blocks.
        let mint_count = def
            .parts
            .iter()
            .filter(|part| {
                matches!(
                    part,
                    TokenPart::Function(f)
                        if f.export == Some(starstream_types::FunctionExport::TokenMint)
                )
            })
            .count();
        let token_impl_count = def
            .parts
            .iter()
            .filter(
                |part| matches!(part, TokenPart::AbiImpl { abi, .. } if abi.as_str() == "Token"),
            )
            .count();

        if mint_count == 0 {
            return Err(TypeError::new(
                TypeErrorKind::TokenMissingMintFn {
                    name: def.name.to_string(),
                },
                def.name.span(),
            ));
        }
        match token_impl_count {
            0 => {
                return Err(TypeError::new(
                    TypeErrorKind::TokenMissingImpl {
                        name: def.name.to_string(),
                    },
                    def.name.span(),
                ));
            }
            1 => {}
            _ => {
                return Err(TypeError::new(
                    TypeErrorKind::TokenDuplicateImpl {
                        name: def.name.to_string(),
                    },
                    def.name.span(),
                ));
            }
        }

        let token_ty = env.root.types[def.name.as_str()].ty.clone();

        env.push_scope();

        let body_result = (|| -> Result<(Vec<TypedTokenPart>, Vec<InferenceTree>), TypeError> {
            let mut parts = Vec::with_capacity(def.parts.len());
            let mut traces = Vec::with_capacity(def.parts.len());
            let mut seen_storage: HashMap<&str, Span> = HashMap::new();

            for part in &def.parts {
                parts.push(match part {
                    TokenPart::Storage(vars) => {
                        let mut typed_vars = Vec::with_capacity(vars.len());
                        for var in vars {
                            if let Some(&first_span) = seen_storage.get(var.name.as_str()) {
                                return Err(TypeError::new(
                                    TypeErrorKind::DuplicateStorageField {
                                        owner_kind: "token",
                                        owner_name: def.name.to_string(),
                                        field_name: var.name.to_string(),
                                    },
                                    var.name.span(),
                                )
                                .with_primary_message("duplicate storage field")
                                .with_secondary(first_span, "first declared here"));
                            }
                            seen_storage.insert(var.name.as_str(), var.name.span());
                            typed_vars.push(self.infer_token_global(
                                env,
                                def.name.as_str(),
                                var,
                            )?);
                        }
                        TypedTokenPart::Storage(typed_vars)
                    }
                    TokenPart::Function(function) => {
                        // `mint fn`s implicitly return unit — the caller-facing
                        // result (a handle to the minted token) is supplied by the
                        // runtime, so an explicit return type is rejected.
                        if function.export == Some(starstream_types::FunctionExport::TokenMint)
                            && function.return_type.is_some()
                        {
                            return Err(TypeError::new(
                                TypeErrorKind::ReturnTypeNotAllowed,
                                function.name.span(),
                            ));
                        }
                        let (func, trace) = self.infer_function(env, function, false, None)?;
                        if function.export == Some(FunctionExport::TokenMint)
                            && let Some(param) = func
                                .ty
                                .params
                                .iter()
                                .find(|param| holds(&param.ty, &|ty| *ty == token_ty))
                        {
                            return Err(TypeError::new(
                                TypeErrorKind::MintTakesOwnToken {
                                    token: def.name.to_string(),
                                    param: param.name.to_string(),
                                },
                                param.ty_span,
                            ));
                        }
                        traces.push(trace);
                        TypedTokenPart::Function(func.into())
                    }
                    TokenPart::AbiImpl { abi, parts } => {
                        let span = abi.span();

                        let parts = parts
                            .iter()
                            .map(|function| {
                                self.in_token_hook = abi.as_str() == "Token";
                                if self.in_token_hook
                                    && let Some(holder) = function.params.first()
                                {
                                    self.borrowed_holders =
                                        vec![holder.name.span_or(function.name.span())];
                                }
                                let result = self.infer_function(env, function, false, None);
                                self.borrowed_holders.clear();
                                self.in_token_hook = false;
                                let (func, trace) = result?;
                                traces.push(trace);
                                Ok(func)
                            })
                            .collect::<Result<Vec<_>, _>>()?;

                        // Assert that the signature sets match. `Token` resolves to
                        // the built-in ABI; other names must be user-declared ABIs.
                        let abi_info = env.root.get_abi(abi)?;
                        self.check_abi_impl(abi, abi_info, &parts)?;

                        TypedTokenPart::AbiImpl {
                            abi: abi_info.clone(),
                            span,
                            parts,
                        }
                    }
                });
            }

            Ok((parts, traces))
        })();

        env.pop_scope();
        let (parts, traces) = body_result?;

        let Some(ty) = env.root.types.get(def.name.as_str()) else {
            unreachable!()
        };
        let Type::Token(token) = &ty.ty else {
            unreachable!()
        };
        Ok((
            TypedTokenDef {
                name: def.name.clone(),
                parts,
                ty: token.clone(),
            },
            self.make_trace("T-Token", None, Some(def.name.to_string()), None, || traces),
        ))
    }

    fn infer_token_global(
        &mut self,
        env: &mut TypeEnv,
        token_name: &str,
        var: &TokenGlobal,
    ) -> Result<TypedTokenGlobal, TypeError> {
        let ty = self.type_from_annotation(env, &var.ty)?;
        // D18: storage cannot hold resource handles.
        if has_handle(&ty) {
            return Err(TypeError::new(
                TypeErrorKind::StorageHandle {
                    owner_kind: "token",
                    owner_name: token_name.to_owned(),
                    binding_name: var.name.to_string(),
                    across_yield: false,
                },
                var.ty.name_span(),
            ));
        }
        env.insert(
            var.name.name.clone(),
            Binding {
                decl_span: var.name.span(),
                mutable: true,
                scheme: Scheme::monomorphic(ty.clone()),
                class: BindingClass::Storage,
                visibility: BindingVisibility::Public,
                abi_narrow_ids: Vec::new(),
            },
        );
        Ok(TypedTokenGlobal {
            indexed: var.indexed,
            name: var.name.clone(),
            ty,
        })
    }

    fn check_abi_impl(
        &self,
        abi_name: &Identifier,
        abi: &AbiType,
        methods: &[TypedFunctionDef],
    ) -> Result<(), TypeError> {
        // TODO: Reusing existing error codes, may want them to be more specific.
        let mut abi_methods = abi
            .methods
            .iter()
            .map(|method| (method.name.as_str(), method))
            .collect::<HashMap<_, _>>();

        for impl_method in methods {
            if let Some(abi_method) = abi_methods.remove(impl_method.name.as_str()) {
                // Method found, make sure the parameter counts match
                if abi_method.ty.params.len() != impl_method.ty.params.len() {
                    return Err(TypeError::new(
                        TypeErrorKind::ArityMismatch {
                            expected: abi_method.ty.params.len(),
                            found: impl_method.ty.params.len(),
                        },
                        impl_method.name.span(),
                    )
                    .with_primary_message(format!(
                        "implemented with {} parameter{} here",
                        impl_method.ty.params.len(),
                        if impl_method.ty.params.len() == 1 {
                            ""
                        } else {
                            "s"
                        },
                    ))
                    .with_secondary(
                        abi_method.name.span,
                        format!(
                            "declared with {} parameter{} here",
                            abi_method.ty.params.len(),
                            if abi_method.ty.params.len() == 1 {
                                ""
                            } else {
                                "s"
                            },
                        ),
                    ));
                }
                // And that the parameter types and `pub` modifiers match
                for (i, (abi_param, impl_param)) in abi_method
                    .ty
                    .params
                    .iter()
                    .zip(impl_method.ty.params.iter())
                    .enumerate()
                {
                    if abi_param.public != impl_param.public {
                        let primary_msg = if abi_param.public {
                            "missing `pub` modifier"
                        } else {
                            "unexpected `pub` modifier"
                        };
                        let secondary_msg = if abi_param.public {
                            "declared `pub` here"
                        } else {
                            "declared private (without `pub`) here"
                        };
                        return Err(TypeError::new(
                            TypeErrorKind::AbiParamVisibilityMismatch {
                                abi_name: abi_name.to_string(),
                                method_name: impl_method.name.to_string(),
                                param_name: impl_param.name.to_string(),
                                expected_public: abi_param.public,
                            },
                            impl_param.name.span(),
                        )
                        .with_primary_message(primary_msg)
                        .with_secondary(abi_param.name.span(), secondary_msg));
                    }
                    if abi_param.ty != impl_param.ty {
                        return Err(TypeError::new(
                            TypeErrorKind::ArgumentTypeMismatch {
                                expected: abi_param.ty.clone(),
                                found: impl_param.ty.clone(),
                                position: i,
                            },
                            impl_param.name.span(),
                        )
                        .with_secondary(
                            abi_param.ty_span,
                            format!("parameter expects `{}`", abi_param.ty.compact_display()),
                        ));
                    }
                }
                // And return type must match
                if abi_method.ty.result != impl_method.ty.result {
                    return Err(TypeError::new(
                        TypeErrorKind::ReturnMismatch {
                            expected: abi_method.ty.result.clone(),
                            found: impl_method.ty.result.clone(),
                        },
                        abi_method.name.span,
                    ));
                }
            } else {
                // Method not in ABI
                return Err(TypeError::new(
                    TypeErrorKind::AbiMethodNotFound {
                        abi_name: abi_name.to_string(),
                        method_name: impl_method.name.to_string(),
                    },
                    impl_method.name.span(),
                ));
            }
        }

        if let Some((abi_method_name, _)) = abi_methods.into_iter().next() {
            // ABI has methods not in impl block
            return Err(TypeError::new(
                TypeErrorKind::AbiMethodNotFound {
                    abi_name: abi_name.to_string(),
                    method_name: abi_method_name.to_owned(),
                },
                abi_name.span(),
            ));
        }

        Ok(())
    }

    fn infer_utxo_global(
        &mut self,
        env: &mut TypeEnv,
        utxo_name: &str,
        var: &UtxoGlobal,
    ) -> Result<TypedUtxoGlobal, TypeError> {
        let ty = self.type_from_annotation(env, &var.ty)?;
        // D18: UTXO storage cannot hold pointers/handles to UTXOs, tokens, or ABIs.
        if has_handle(&ty) {
            return Err(TypeError::new(
                TypeErrorKind::StorageHandle {
                    owner_kind: "utxo",
                    owner_name: utxo_name.to_owned(),
                    binding_name: var.name.to_string(),
                    across_yield: false,
                },
                var.ty.name_span(),
            ));
        }
        env.insert(
            var.name.name.clone(),
            Binding {
                decl_span: var.name.span(),
                mutable: true,
                scheme: Scheme::monomorphic(ty.clone()),
                class: BindingClass::Storage,
                visibility: BindingVisibility::Public,
                abi_narrow_ids: Vec::new(),
            },
        );
        Ok(TypedUtxoGlobal {
            name: var.name.clone(),
            ty,
        })
    }

    fn lookup_struct_info<'a>(
        &self,
        env: &'a TypeEnv,
        name: &[Identifier],
    ) -> Result<&'a StructConstructor, TypeError> {
        let (last, path) = name.split_last().unwrap();
        let ns = env.root.get_child(path)?;
        ns.struct_constructors.get(last.as_str()).ok_or_else(|| {
            TypeError::new(
                TypeErrorKind::UnknownStruct {
                    name: last.to_string(),
                },
                last.span(),
            )
        })
    }

    fn refresh_type_params(
        next_type_var: &mut TypeVarIdGen,
        ty: &Type,
        type_params: &[TypeParam],
    ) -> Type {
        if type_params.is_empty() {
            return ty.clone();
        }
        let fresh_args: Vec<Type> = type_params
            .iter()
            .map(|_| Type::Var(next_type_var.fresh()))
            .collect();
        Self::apply_type_args(ty, type_params, &fresh_args)
    }

    /// Substitute type parameters with concrete args in a template.
    fn apply_type_args(template_ty: &Type, type_params: &[TypeParam], type_args: &[Type]) -> Type {
        let mapping: HashMap<TypeVarId, Type> = type_params
            .iter()
            .zip(type_args.iter())
            .map(|(param, arg)| (param.id, arg.clone()))
            .collect();

        let mut ty = template_ty
            .substitute_type(&mapping, &Default::default())
            .into_owned();
        if let Type::Enum(ref mut enum_type) = ty {
            Arc::make_mut(enum_type).type_args = type_args.to_vec();
        }

        ty
    }

    fn bind_pattern_identifier(
        &mut self,
        env: &mut TypeEnv,
        ident: &Identifier,
        ty: Type,
        mutable: bool,
        visibility: BindingVisibility,
        abi_narrow_ids: Vec<u64>,
    ) -> Result<(), TypeError> {
        if env.get_in_current_scope(&ident.name).is_some() {
            return Err(TypeError::new(
                TypeErrorKind::Redeclaration {
                    name: ident.name.clone(),
                },
                ident.span(),
            ));
        }

        // B1 + D4: local bindings are monomorphic — polymorphic values such as
        // `Option::None` are constrained at their first instantiation rather
        // than generalized into a polymorphic scheme.
        let applied = self.apply(&ty);
        env.insert(
            ident.name.clone(),
            Binding {
                decl_span: ident.span(),
                mutable,
                scheme: Scheme::monomorphic(applied),
                class: BindingClass::Local,
                visibility,
                abi_narrow_ids,
            },
        );
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn infer_pattern(
        &mut self,
        env: &mut TypeEnv,
        pattern: &Pattern,
        expected_ty: &Type,
        value_span: Span,
        mutable: bool,
        visibility: BindingVisibility,
        value_expr: Option<&TypedExpr>,
    ) -> Result<(TypedPattern, Vec<InferenceTree>), TypeError> {
        match pattern {
            Pattern::Name(name) => {
                let (last, rest) = name.split_last().unwrap();
                if rest.is_empty() {
                    // D10: bare identifiers in patterns always introduce fresh
                    // lexical bindings (shadowing module-level functions,
                    // events, effects, etc.). Enum unit variants must be
                    // qualified (`Enum::Variant`).
                    let abi_narrow_ids = value_expr
                        .map(|expr| self.expr_abi_narrow_ids(env, expr))
                        .unwrap_or_default();
                    self.bind_pattern_identifier(
                        env,
                        last,
                        expected_ty.clone(),
                        mutable,
                        visibility,
                        abi_narrow_ids,
                    )?;
                    return Ok((TypedPattern::Binding(last.clone()), Vec::new()));
                }
                let ns = env.root.get_child(rest)?;
                if let Some(constant) = ns.constants.get(last.as_str()).cloned() {
                    // B2: freshen generic type parameters on prelude/generic
                    // enum variant constructors (e.g. `Option::None`) per use.
                    let constant_ty = Self::refresh_type_params(
                        &mut self.next_type_var,
                        &constant.ty,
                        &constant.type_params,
                    );
                    // Identifier matching a constant is a test against that constant.
                    let (.., unify_trace) = self.unify(
                        expected_ty,
                        &constant_ty,
                        value_span,
                        last.span,
                        TypeErrorKind::PatternEnumMismatch {
                            enum_name: rest.last().unwrap_or(last).to_string(),
                            found: expected_ty.clone(),
                        },
                    )?;
                    Ok((
                        TypedPattern::Constant {
                            name: name.clone(),
                            variant: constant.variant,
                        },
                        vec![unify_trace],
                    ))
                } else {
                    // Scoped identifier not matching any constant is not valid.
                    Err(TypeError::new(
                        TypeErrorKind::UnknownName {
                            name: last.to_string(),
                        },
                        last.span,
                    ))
                }
            }
            Pattern::Wildcard { .. } => {
                // Wildcard matches anything but doesn't introduce a binding
                Ok((TypedPattern::Wildcard, Vec::new()))
            }
            Pattern::Literal { value, span } => {
                // Literal patterns must match the expected type
                let literal_ty = match value {
                    // Like an integer literal expression: the scrutinee decides
                    // the type, and `settle_int_vars` checks the value fits.
                    Literal::Integer(literal) => {
                        let ty = self.fresh_int_var();
                        if let Type::Var(id) = &ty {
                            self.int_literal_values
                                .insert(*id, PendingIntLiteral::new(literal.clone(), *span));
                        }
                        ty
                    }
                    Literal::Boolean(_) => Type::Bool,
                    Literal::Unit => Type::Unit,
                };
                let (.., unify_trace) = self.unify(
                    expected_ty,
                    &literal_ty,
                    value_span,
                    *span,
                    TypeErrorKind::GeneralMismatch {
                        expected: self.apply_for_display(expected_ty),
                        found: self.apply_for_display(&literal_ty),
                    },
                )?;
                Ok((TypedPattern::Literal(value.clone()), vec![unify_trace]))
            }
            Pattern::Struct { name, fields } => {
                let mut info = self.lookup_struct_info(env, name)?.clone();
                // B2: freshen any generic type parameters on struct/variant constructors.
                info.ty =
                    Self::refresh_type_params(&mut self.next_type_var, &info.ty, &info.type_params);
                let (.., unify_trace) = self.unify(
                    expected_ty,
                    &info.ty,
                    value_span,
                    name.last().unwrap().span(),
                    TypeErrorKind::GeneralMismatch {
                        expected: info.ty.clone(),
                        found: expected_ty.clone(),
                    },
                )?;
                let mut traces = vec![unify_trace];

                let mut expected_fields = info
                    .fields()
                    .iter()
                    .map(|field| (field.name.to_string(), field.clone()))
                    .collect::<HashMap<_, _>>();

                let mut typed_fields = Vec::with_capacity(fields.len());
                let mut seen = HashMap::new();
                for field in fields {
                    if let Some(previous_span) = seen.get(&field.name.name) {
                        return Err(TypeError::new(
                            TypeErrorKind::DuplicateStructLiteralField {
                                field_name: field.name.name.clone(),
                            },
                            field.name.span(),
                        )
                        .with_primary_message("duplicate")
                        .with_secondary(*previous_span, "first used here"));
                    }
                    seen.insert(field.name.name.clone(), field.name.span());

                    let expected_field =
                        expected_fields.remove(field.name.as_str()).ok_or_else(|| {
                            TypeError::new(
                                TypeErrorKind::UnknownStructField {
                                    struct_name: name.last().unwrap().to_string(),
                                    field_name: field.name.to_string(),
                                },
                                field.name.span(),
                            )
                        })?;

                    let field_value_expr = value_expr.and_then(|expr| match &expr.kind {
                        TypedExprKind::StructConstructor {
                            fields: val_fields, ..
                        } => val_fields
                            .iter()
                            .find(|vf| vf.name.as_str() == field.name.as_str())
                            .map(|vf| &vf.value.node),
                        _ => None,
                    });

                    let (typed_pattern, mut pattern_traces) = self.infer_pattern(
                        env,
                        &field.pattern,
                        &expected_field.ty,
                        value_span,
                        mutable,
                        visibility,
                        field_value_expr,
                    )?;
                    traces.append(&mut pattern_traces);
                    typed_fields.push(TypedStructPatternField {
                        name: field.name.clone(),
                        pattern: Box::new(typed_pattern),
                    });
                }

                if let Some((field_name, _)) = expected_fields.into_iter().next() {
                    return Err(TypeError::new(
                        TypeErrorKind::MissingStructField {
                            struct_name: name.last().unwrap().to_string(),
                            field_name,
                        },
                        name.last().unwrap().span(),
                    ));
                }

                Ok((
                    TypedPattern::Struct {
                        name: name.clone(),
                        fields: typed_fields,
                    },
                    traces,
                ))
            }
            Pattern::Tuple { name, fields } => {
                let (last, rest) = name.split_last().unwrap();
                let enum_name = rest.last().map(|n| n.as_str()).unwrap_or("<anonymous>>");
                let ns = env.root.get_child(rest)?;
                let Some(callee) = ns.constants.get(last.as_str()).cloned() else {
                    return Err(TypeError::new(
                        TypeErrorKind::UnknownName {
                            name: last.to_string(),
                        },
                        last.span,
                    ));
                };
                // B2: freshen generic type parameters on prelude/generic tuple
                // variant constructors (e.g. `Option::Some`, `Result::Ok`, `Result::Err`).
                let callee_ty = Self::refresh_type_params(
                    &mut self.next_type_var,
                    &callee.ty,
                    &callee.type_params,
                );
                let Type::Function(func) = callee_ty else {
                    return Err(TypeError::new(
                        TypeErrorKind::UnknownName {
                            name: last.to_string(),
                        },
                        last.span,
                    ));
                };
                let Some(StaticFunction::Constructor { .. }) = &func.callee else {
                    return Err(TypeError::new(
                        TypeErrorKind::UnknownEnumVariant {
                            enum_name: enum_name.to_owned(),
                            variant_name: last.to_string(),
                        },
                        last.span,
                    ));
                };
                if fields.len() != func.params.len() {
                    return Err(TypeError::new(
                        TypeErrorKind::EnumPayloadMismatch {
                            enum_name: enum_name.to_owned(),
                            variant_name: last.to_string(),
                            expected: EnumPayloadKind::tuple(func.params.len()),
                            found: EnumPayloadKind::tuple(fields.len()),
                        },
                        last.span,
                    ));
                }
                let (_, unify_trace) = self.unify(
                    expected_ty,
                    &func.result,
                    value_span,
                    last.span,
                    TypeErrorKind::PatternEnumMismatch {
                        enum_name: enum_name.to_owned(),
                        found: self.apply_for_display(expected_ty),
                    },
                )?;
                let mut traces = vec![unify_trace];
                let mut typed = Vec::with_capacity(fields.len());
                for (index, (pattern, param)) in fields.iter().zip(&func.params).enumerate() {
                    let arg_value_expr = value_expr.and_then(|expr| match &expr.kind {
                        TypedExprKind::Call { args, .. } => args.get(index).map(|a| &a.node),
                        _ => None,
                    });
                    let (typed_pattern, mut pattern_traces) = self.infer_pattern(
                        env,
                        pattern,
                        &param.ty,
                        value_span,
                        mutable,
                        visibility,
                        arg_value_expr,
                    )?;
                    traces.append(&mut pattern_traces);
                    typed.push(typed_pattern);
                }
                Ok((
                    TypedPattern::Tuple {
                        name: name.clone(),
                        fields: typed,
                    },
                    traces,
                ))
            }
            Pattern::AnonTuple { fields, span } => {
                // The scrutinee must be a tuple with one type per field.
                let field_tys: Vec<Type> = fields.iter().map(|_| self.fresh_var()).collect();
                let tuple_ty = Type::Tuple(Arc::new(field_tys.clone()));
                let (_, unify_trace) = self.unify(
                    expected_ty,
                    &tuple_ty,
                    value_span,
                    *span,
                    TypeErrorKind::PatternTupleMismatch {
                        arity: fields.len(),
                        found: self.apply_for_display(expected_ty),
                    },
                )?;
                let mut traces = vec![unify_trace];
                let mut typed = Vec::with_capacity(fields.len());
                for (index, (pattern, ty)) in fields.iter().zip(&field_tys).enumerate() {
                    let elem_value_expr = value_expr.and_then(|expr| match &expr.kind {
                        TypedExprKind::Tuple(items) => items.get(index).map(|i| &i.node),
                        _ => None,
                    });
                    let (typed_pattern, mut pattern_traces) = self.infer_pattern(
                        env,
                        pattern,
                        ty,
                        value_span,
                        mutable,
                        visibility,
                        elem_value_expr,
                    )?;
                    traces.append(&mut pattern_traces);
                    typed.push(typed_pattern);
                }
                Ok((TypedPattern::AnonTuple { fields: typed }, traces))
            }
        }
    }

    fn check_unique_params(
        callable_kind: &'static str,
        callable_name: &str,
        params: &[starstream_types::FunctionParam],
    ) -> Result<(), TypeError> {
        let mut seen: HashMap<&str, Span> = HashMap::new();
        for param in params {
            if let Some(&first_span) = seen.get(param.name.as_str()) {
                return Err(TypeError::new(
                    TypeErrorKind::DuplicateParameter {
                        callable_kind,
                        callable_name: callable_name.to_owned(),
                        param_name: param.name.to_string(),
                    },
                    param.name.span(),
                )
                .with_primary_message("duplicate parameter")
                .with_secondary(first_span, "first declared here"));
            }
            seen.insert(param.name.as_str(), param.name.span());
        }
        Ok(())
    }

    fn function_def_to_type(
        &mut self,
        env: &TypeEnv,
        function: &FunctionDef,
    ) -> Result<FunctionType, TypeError> {
        // D5: formal parameter names must be unique per callable.
        Self::check_unique_params("function", function.name.as_str(), &function.params)?;
        // Visit param & return types.
        let params = function
            .params
            .iter()
            .map(|param| {
                Ok(TypedFunctionParam {
                    ty: self.type_from_annotation(env, &param.ty)?,
                    public: param.public,
                    name: param.name.clone(),
                    ty_span: param.ty.name_span(),
                })
            })
            .collect::<Result<Vec<_>, _>>()?;
        let expected_return = match &function.return_type {
            Some(annotation) => self.type_from_annotation(env, annotation)?,
            None => Type::unit(),
        };
        let id = *self
            .function_names
            .entry(function)
            .or_insert_with(|| self.next_name_id.fresh());
        Ok(FunctionType {
            params,
            result: expected_return.clone(),
            kind: FunctionKind::Normal,
            name_span: function.name.span,
            callee: Some(StaticFunction::Named(id)),
        })
    }

    fn infer_function(
        &mut self,
        env: &mut TypeEnv,
        function: &FunctionDef,
        in_utxo: bool,
        owner_utxo: Option<&str>,
    ) -> Result<(TypedFunctionDef, InferenceTree), TypeError> {
        let func_ty = Arc::new(self.function_def_to_type(env, function)?);
        let return_span = function.return_span();

        // Insert function into environment. Happens before code so that recursion is allowed.
        env.insert(
            function.name.to_string(),
            Binding {
                decl_span: function.name.span,
                mutable: false,
                scheme: Scheme::monomorphic(Type::Function(func_ty.clone())),
                class: BindingClass::Function,
                visibility: BindingVisibility::Private,
                abi_narrow_ids: Vec::new(),
            },
        );

        let fn_scope_depth = env.scope_depth();
        env.push_scope();
        let mut private_param_decl_spans = Vec::new();
        for param in &func_ty.params {
            let decl_span = param.name.span_or(function.name.span());
            if !param.public {
                private_param_decl_spans.push(decl_span);
            }
            env.insert(
                param.name.name.clone(),
                Binding {
                    decl_span,
                    mutable: false,
                    scheme: Scheme::monomorphic(param.ty.clone()),
                    class: BindingClass::Local,
                    visibility: if param.public {
                        BindingVisibility::Public
                    } else {
                        BindingVisibility::Private
                    },
                    abi_narrow_ids: Vec::new(),
                },
            );
        }

        let mut ctx = FunctionCtx {
            expected_return: func_ty.result.clone(),
            return_span,
            private_param_decl_spans,
            is_coroutine: function.export == Some(starstream_types::FunctionExport::UtxoMain),
            in_utxo,
            owner_utxo: owner_utxo.map(ToOwned::to_owned),
            fn_scope_depth,
            loop_depth: 0,
            yield_live_locals: Vec::new(),
        };

        let body = self.infer_block(env, &function.body, &mut ctx, true);
        let int_checks = self.settle_int_vars();
        env.pop_scope();
        let (typed_body, body_traces) = body?;
        int_checks?;

        // D18: re-check locals that were live across `yield` now that all type
        // variables in the body have been resolved.
        for (name, decl_span, ty, yield_span) in &ctx.yield_live_locals {
            let resolved = self.apply(ty);
            if has_handle(&resolved) {
                return Err(TypeError::new(
                    TypeErrorKind::StorageHandle {
                        owner_kind: "utxo",
                        owner_name: ctx
                            .owner_utxo
                            .clone()
                            .unwrap_or_else(|| "<utxo>".to_owned()),
                        binding_name: name.clone(),
                        across_yield: true,
                    },
                    *yield_span,
                )
                .with_primary_message(format!("`{name}` holds a handle across this `yield`"))
                .with_secondary(*decl_span, "handle variable declared here"));
            }
        }

        // Every path must produce a value: either the body ends in a tail
        // expression or it diverges on every path with `return`/`resume`.
        if func_ty.result != Type::unit()
            && typed_body.tail_expression.is_none()
            && !Self::block_diverges(&typed_body)
        {
            return Err(TypeError::new(
                TypeErrorKind::MissingReturn {
                    expected: func_ty.result.clone(),
                },
                function.name.span_or(return_span),
            )
            .with_help("add a `return` or tail expression to satisfy the signature"));
        }

        let subject = self.maybe_string(|| function.name.name.clone());
        let result = self.maybe_string(|| self.format_type(&ctx.expected_return));
        let trace = self.make_trace("T-Fn", None, subject, result, || body_traces);

        Ok((
            TypedFunctionDef {
                export: function.export.clone(),
                name: function.name.clone(),
                id: *self.function_names.get(function).unwrap(),
                ty: func_ty,
                body: typed_body,
            },
            trace,
        ))
    }

    fn infer_test(
        &mut self,
        env: &mut TypeEnv,
        test: &TestDef,
    ) -> Result<(TypedTestDef, InferenceTree), TypeError> {
        let fn_scope_depth = env.scope_depth();
        env.push_scope();

        let mut ctx = FunctionCtx {
            expected_return: Type::Unit,
            return_span: DUMMY_SPAN,
            private_param_decl_spans: Default::default(),
            is_coroutine: false,
            in_utxo: false,
            owner_utxo: None,
            fn_scope_depth,
            loop_depth: 0,
            yield_live_locals: Vec::new(),
        };

        let body = self.infer_block(env, &test.body, &mut ctx, true);
        let int_checks = self.settle_int_vars();
        env.pop_scope();
        let (typed_body, body_traces) = body?;
        int_checks?;

        let subject = self.maybe_string(|| {
            test.description
                .as_ref()
                .map(|x| x.to_string())
                .unwrap_or_default()
        });
        let result = self.maybe_string(|| self.format_type(&ctx.expected_return));
        let trace = self.make_trace("T-Test", None, subject, result, || body_traces);

        Ok((
            TypedTestDef {
                description: test.description.clone(),
                body: typed_body,
            },
            trace,
        ))
    }

    /// Type-check a single statement, yielding its typed form and an inference trace.
    fn infer_statement(
        &mut self,
        env: &mut TypeEnv,
        statement: &Statement,
        ctx: &mut FunctionCtx,
    ) -> Result<(TypedStatement, InferenceTree), TypeError> {
        let env_context = self.maybe_string(|| self.format_env(env));
        let stmt_repr = self.maybe_string(|| self.format_statement_src(statement));
        match statement {
            Statement::VariableDeclaration {
                public,
                mutable,
                pattern,
                ty,
                value,
                else_branch,
            } => {
                let simple_binding = match pattern {
                    Pattern::Name(name) if name.len() == 1 => Some(&name[0]),
                    _ => None,
                };
                if let Some(name) = simple_binding
                    && let Some(previous_decl) = env.get_in_current_scope(&name.name)
                {
                    return Err(TypeError::new(
                        TypeErrorKind::Redeclaration {
                            name: name.name.clone(),
                        },
                        name.span_or(value.span),
                    )
                    .with_secondary(previous_decl.decl_span, "previously defined here"));
                }

                let (mut typed_value, value_trace) = self.infer_expr(env, value, ctx)?;
                let mut children = vec![value_trace];
                let mut value_type = self.apply(&typed_value.node.ty);

                if let Some(ty) = ty {
                    // Binding has a type annotation, so unify it with the initial value.
                    let expected_type = self.type_from_annotation(env, ty)?;
                    typed_value = self.coerce(typed_value, &expected_type);
                    value_type = self.apply(&typed_value.node.ty);
                    let (new_value_type, unify_trace) = self.unify(
                        &expected_type,
                        &value_type,
                        simple_binding.map_or(value.span, |name| name.span_or(value.span)),
                        value.span,
                        TypeErrorKind::AssignmentMismatch {
                            name: simple_binding
                                .map_or_else(|| "pattern".to_string(), |name| name.name.clone()),
                            expected: self.apply_for_display(&expected_type),
                            found: self.apply_for_display(&value_type),
                        },
                    )?;
                    value_type = new_value_type;
                    children.push(unify_trace);
                }

                let value_visibility = self.source_expr_visibility(env, value);
                if *public && value_visibility != BindingVisibility::Public {
                    let help = if let Some(param_name) =
                        self.private_parameter_rhs_name(env, value, ctx)
                    {
                        format!(
                            "`{param_name}` is a private parameter; declare it as `pub {param_name}: ...` in the function signature if callers should provide a public value here.",
                        )
                    } else if let Some(name) = simple_binding {
                        format!(
                            "`{}` is public; wrap private RHS with `disclose(...)`, e.g., `let pub {} = disclose(expr);`",
                            name.name, name.name
                        )
                    } else {
                        "the pattern bindings are public; wrap the private RHS with `disclose(...)`"
                            .to_string()
                    };
                    return Err(TypeError::new(
                        TypeErrorKind::ExplicitDisclosureRequiredForPublicBinding {
                            variable_name: simple_binding.map_or_else(
                                || "pattern binding".to_string(),
                                |name| name.name.clone(),
                            ),
                        },
                        value.span,
                    )
                    .with_help(help));
                }

                let typed_else_branch = if let Some(block) = else_branch {
                    let (typed_block, mut else_traces) =
                        self.infer_block(env, block, ctx, false)?;
                    children.append(&mut else_traces);
                    if !Self::block_diverges(&typed_block) {
                        return Err(TypeError::new(
                            TypeErrorKind::LetElseDoesNotDiverge,
                            block.span,
                        )
                        .with_help(
                            "make the `else` block exit control flow with `return` or `resume`",
                        ));
                    }
                    Some(typed_block)
                } else {
                    None
                };

                let visibility = if *public {
                    BindingVisibility::Public
                } else {
                    BindingVisibility::Private
                };
                let (typed_pattern, mut pattern_traces) = self.infer_pattern(
                    env,
                    pattern,
                    &value_type,
                    value.span,
                    *mutable,
                    visibility,
                    Some(&typed_value.node),
                )?;
                children.append(&mut pattern_traces);

                if typed_else_branch.is_none() {
                    let missing = super::exhaustiveness::missing_patterns(
                        &self.apply(&value_type),
                        &typed_pattern,
                    );
                    if !missing.is_empty() {
                        let examples = missing
                            .iter()
                            .take(5)
                            .map(|pattern| format!("`{pattern}`"))
                            .collect::<Vec<_>>()
                            .join(", ");
                        return Err(TypeError::new(
                            TypeErrorKind::RefutableLetPattern {
                                missing_patterns: missing,
                            },
                            value.span,
                        )
                        .with_primary_message("this value may not match the pattern")
                        .with_help(format!(
                            "add an `else` block to handle unmatched values such as {examples}"
                        )));
                    }
                }

                let value_type_repr = self.maybe_string(|| self.format_type(&value_type));
                let tree = self.make_trace(
                    "T-Let",
                    env_context.clone(),
                    stmt_repr.clone(),
                    value_type_repr,
                    || children,
                );

                Ok((
                    TypedStatement::VariableDeclaration {
                        public: *public,
                        mutable: *mutable,
                        pattern: typed_pattern,
                        value: typed_value,
                        else_branch: typed_else_branch,
                    },
                    tree,
                ))
            }
            Statement::Assignment { target, value } => {
                let binding = match env.get(&target.name).cloned() {
                    Some(binding) => binding,
                    None => {
                        if let Some(outer) = env.get_captured_outer(&target.name) {
                            return Err(TypeError::new(
                                TypeErrorKind::EffectHandlerCapture {
                                    name: target.name.clone(),
                                    is_storage: outer.class == BindingClass::Storage,
                                },
                                target.span_or(value.span),
                            )
                            .with_primary_message("accessed inside effect handler")
                            .with_secondary(
                                outer.decl_span,
                                "declared outside the effect handler here",
                            ));
                        }
                        return Err(TypeError::new(
                            TypeErrorKind::UnknownName {
                                name: target.name.clone(),
                            },
                            target.span_or(value.span),
                        ));
                    }
                };

                if !binding.mutable {
                    return Err(TypeError::new(
                        TypeErrorKind::AssignmentToImmutable {
                            name: target.name.clone(),
                        },
                        target.span_or(value.span),
                    )
                    .with_primary_message("assigned here")
                    .with_secondary(binding.decl_span, "declared without `mut` here")
                    .with_help("consider changing `let` to `let mut`"));
                }

                let expected_type = self.instantiate(&binding.scheme);
                let (typed_value, value_trace) = self.infer_expr(env, value, ctx)?;
                let value_visibility = self.source_expr_visibility(env, value);
                if binding.visibility == BindingVisibility::Public
                    && value_visibility != BindingVisibility::Public
                {
                    let binding_kind = if binding.class == BindingClass::Storage {
                        "storage binding"
                    } else {
                        "public binding"
                    };
                    let help = if let Some(param_name) =
                        self.private_parameter_rhs_name(env, value, ctx)
                    {
                        format!(
                            "`{param_name}` is a private parameter; declare it as `pub {param_name}: ...` in the function signature if callers should provide a public value here.",
                        )
                    } else {
                        format!(
                            "`{}` is a {binding_kind}; wrap private RHS with `disclose(...)`, e.g., `{} = disclose(expr);`",
                            target.name, target.name
                        )
                    };
                    return Err(TypeError::new(
                        TypeErrorKind::ExplicitDisclosureRequiredForPublicBinding {
                            variable_name: target.name.clone(),
                        },
                        value.span,
                    )
                    .with_help(help));
                }
                let typed_value = self.coerce(typed_value, &expected_type);
                let actual_type = &typed_value.node.ty;

                let (_, unify_trace) = self.unify(
                    actual_type,
                    &expected_type,
                    value.span,
                    target.span_or(value.span),
                    TypeErrorKind::AssignmentMismatch {
                        name: target.name.clone(),
                        expected: self.apply_for_display(&expected_type),
                        found: self.apply_for_display(actual_type),
                    },
                )?;

                // D17: propagate narrowed ABI capability provenance across assignment.
                let new_narrow_ids = self.expr_abi_narrow_ids(env, &typed_value.node);
                if let Some(target_binding) = env.get_mut(&target.name) {
                    target_binding.abi_narrow_ids = new_narrow_ids;
                }

                let expected_repr = self.maybe_string(|| self.format_type(&expected_type));
                let tree = self.make_trace(
                    "T-Assign",
                    env_context.clone(),
                    stmt_repr.clone(),
                    expected_repr,
                    || vec![value_trace, unify_trace],
                );

                Ok((
                    TypedStatement::Assignment {
                        target: target.clone(),
                        value: typed_value,
                    },
                    tree,
                ))
            }
            Statement::Return(value) => {
                let result_repr = self.maybe_string(|| self.format_type(&ctx.expected_return));
                match value {
                    Some(expr) => {
                        let (typed_expr, expr_trace) = self.infer_expr(env, expr, ctx)?;
                        let typed_expr = self.coerce(typed_expr, &ctx.expected_return);
                        let actual_type = &typed_expr.node.ty;
                        let (_, unify_trace) = self.unify(
                            actual_type,
                            &ctx.expected_return,
                            expr.span,
                            ctx.return_span,
                            TypeErrorKind::ReturnMismatch {
                                expected: self.apply_for_display(&ctx.expected_return),
                                found: self.apply_for_display(actual_type),
                            },
                        )?;
                        let tree = self.make_trace(
                            "T-Return",
                            env_context,
                            stmt_repr,
                            result_repr,
                            || vec![expr_trace, unify_trace],
                        );
                        Ok((TypedStatement::Return(Some(typed_expr)), tree))
                    }
                    None => {
                        let unit = Type::unit();
                        let (_, unify_trace) = self.unify(
                            &unit,
                            &ctx.expected_return,
                            ctx.return_span,
                            ctx.return_span,
                            TypeErrorKind::ReturnMismatch {
                                expected: self.apply_for_display(&ctx.expected_return),
                                found: self.apply_for_display(&unit),
                            },
                        )?;
                        let tree = self.make_trace(
                            "T-ReturnUnit",
                            env_context,
                            stmt_repr,
                            result_repr,
                            || vec![unify_trace],
                        );
                        Ok((TypedStatement::Return(None), tree))
                    }
                }
            }
            Statement::While { condition, body } => {
                ctx.loop_depth += 1;
                let loop_result = (|| -> Result<_, TypeError> {
                    let (typed_condition, cond_trace) = self.infer_expr(env, condition, ctx)?;
                    let bool_check = self.require_bool(
                        &typed_condition.node.ty,
                        condition.span,
                        ConditionContext::While,
                    )?;

                    let (typed_body, body_traces) = self.infer_block(env, body, ctx, false)?;
                    Ok((
                        typed_condition,
                        cond_trace,
                        bool_check,
                        typed_body,
                        body_traces,
                    ))
                })();
                ctx.loop_depth -= 1;
                let (typed_condition, cond_trace, bool_check, typed_body, body_traces) =
                    loop_result?;

                let mut children = vec![cond_trace, bool_check];
                children.extend(body_traces);

                let unit_result = self.maybe_string(|| "()".to_string());
                let tree = self.make_trace(
                    "T-While",
                    env_context.clone(),
                    stmt_repr.clone(),
                    unit_result,
                    || children,
                );

                Ok((
                    TypedStatement::While {
                        condition: typed_condition,
                        body: typed_body,
                    },
                    tree,
                ))
            }
            Statement::Expression(expr) => {
                let (typed_expr, expr_trace) = self.infer_expr(env, expr, ctx)?;
                let unit_result = self.maybe_string(|| "()".to_string());
                let tree = self.make_trace("T-Expr", env_context, stmt_repr, unit_result, || {
                    vec![expr_trace]
                });
                Ok((TypedStatement::Expression(typed_expr), tree))
            }
            Statement::Resume { span } => {
                if !ctx.in_utxo {
                    return Err(TypeError::new(TypeErrorKind::ResumeOutsideUtxo, *span));
                }
                // Do like `return ();`
                let result_repr = self.maybe_string(|| self.format_type(&ctx.expected_return));
                let (_, unify_trace) = self.unify(
                    &Type::Unit,
                    &ctx.expected_return,
                    *span,
                    ctx.return_span,
                    TypeErrorKind::ReturnMismatch {
                        expected: self.apply_for_display(&ctx.expected_return),
                        found: Type::Unit,
                    },
                )?;
                let tree = self.make_trace("T-Resume", env_context, stmt_repr, result_repr, || {
                    vec![unify_trace]
                });
                Ok((TypedStatement::Resume, tree))
            }
            Statement::TryWith { subject, effects } => {
                let (subject, mut children) = self.infer_block(env, subject, ctx, false)?;
                // Require block to return unit for now - we could make try-with an expression later?
                let (_, unit_trace) = self.unify(
                    &Type::Unit,
                    subject.ty(),
                    ctx.return_span,
                    subject.tail_span(),
                    TypeErrorKind::GeneralMismatch {
                        expected: Type::Unit,
                        found: self.apply_for_display(subject.ty()),
                    },
                )?;
                children.push(unit_trace);

                let mut typed_effects: Vec<TypedEffectHandler> = Vec::with_capacity(effects.len());
                for handler in effects {
                    let (ty, _) = self.lookup_name(env, &handler.effect)?;
                    let Type::Function(func) = ty else {
                        return Err(TypeError::new(
                            TypeErrorKind::NotAFunction {
                                found: self.apply_for_display(&ty),
                            },
                            handler.effect.last().unwrap().span,
                        ));
                    };
                    if func.kind != FunctionKind::Raise {
                        return Err(TypeError::new(
                            TypeErrorKind::WithRequiresEffect {
                                function_name: handler.effect.last().unwrap().to_string(),
                                wrong_keyword: func.kind,
                            },
                            handler.effect.last().unwrap().span,
                        ));
                    }
                    if func.params.len() != handler.params.len() {
                        return Err(TypeError::new(
                            TypeErrorKind::ArityMismatch {
                                expected: func.params.len(),
                                found: handler.params.len(),
                            },
                            handler.effect.last().unwrap().span,
                        ));
                    }

                    // D12: effect handlers cannot access enclosing local variables
                    // or storage fields. Push a handler barrier and always pop it
                    // even when checking the handler body returns an error.
                    env.push_handler_scope();
                    let handler_result = (|| -> Result<TypedEffectHandler, TypeError> {
                        let mut typed_patterns = Vec::with_capacity(handler.params.len());
                        for (param, handler_param) in func.params.iter().zip(&handler.params) {
                            let pat = match handler_param {
                                starstream_types::EffectHandlerParam::Name(ident) => {
                                    Pattern::Name(vec![ident.clone()])
                                }
                                starstream_types::EffectHandlerParam::Wildcard { span } => {
                                    Pattern::Wildcard { span: *span }
                                }
                            };
                            let (tp, trace) = self.infer_pattern(
                                env,
                                &pat,
                                &param.ty,
                                DUMMY_SPAN,
                                false,
                                BindingVisibility::Private,
                                None,
                            )?;
                            typed_patterns.push(tp);
                            children.extend(trace);
                        }

                        let (block, trace) = self.infer_block(env, &handler.body, ctx, false)?;
                        children.extend(trace);
                        let (_, unit_trace) = self.unify(
                            &func.result,
                            block.ty(),
                            func.name_span,
                            block.tail_span(),
                            TypeErrorKind::GeneralMismatch {
                                expected: self.apply_for_display(&func.result),
                                found: self.apply_for_display(block.ty()),
                            },
                        )?;
                        children.push(unit_trace);

                        Ok(TypedEffectHandler {
                            effect: handler.effect.clone(),
                            ty: func,
                            params: typed_patterns,
                            body: block,
                        })
                    })();
                    env.pop_handler_scope();
                    typed_effects.push(handler_result?);
                }
                let tree = self.make_trace("T-TryWith", env_context, stmt_repr, None, || children);
                Ok((
                    TypedStatement::TryWith {
                        subject,
                        effects: typed_effects,
                    },
                    tree,
                ))
            }
        }
    }

    /// Whether evaluating this block is guaranteed not to continue with the
    /// statement following it. This is deliberately structural: a `let ...
    /// else` fallback, or a function body without a tail expression, must
    /// make its exit explicit on every control-flow path.
    /// Merge one `if` branch into the type of the branches before it, given
    /// with the span of the branch it came from. A branch's type is its tail
    /// expression's, or `()` without one. Returns the merged type and the span
    /// to report it at.
    fn merge_if_branch(
        &mut self,
        current: Option<(Type, Span)>,
        branch: &TypedBlock,
        block_span: Span,
        children: &mut Vec<InferenceTree>,
    ) -> Result<(Type, Span), TypeError> {
        let (ty, span) = branch
            .tail_expression
            .as_ref()
            .map_or((Type::Unit, block_span), |tail| {
                (tail.node.ty.clone(), tail.span)
            });
        let Some((current, current_span)) = current else {
            return Ok((ty, span));
        };
        let (merged, unify_trace) = self.unify(
            &current,
            &ty,
            current_span,
            span,
            TypeErrorKind::GeneralMismatch {
                expected: self.apply_for_display(&current),
                found: self.apply_for_display(&ty),
            },
        )?;
        children.push(unify_trace);
        Ok((merged, current_span))
    }

    fn block_diverges(block: &TypedBlock) -> bool {
        block.statements.iter().any(Self::statement_diverges)
            || block
                .tail_expression
                .as_ref()
                .is_some_and(|expr| Self::expr_diverges(&expr.node))
    }

    fn statement_diverges(statement: &TypedStatement) -> bool {
        match statement {
            TypedStatement::Return(_) | TypedStatement::Resume => true,
            TypedStatement::Expression(expr) => Self::expr_diverges(&expr.node),
            // Handlers resume at the `raise` point, so only the body matters.
            TypedStatement::TryWith { subject, .. } => Self::block_diverges(subject),
            _ => false,
        }
    }

    fn expr_diverges(expr: &TypedExpr) -> bool {
        match &expr.kind {
            TypedExprKind::Block(block) => Self::block_diverges(block),
            TypedExprKind::If {
                branches,
                else_branch: Some(else_branch),
            } => {
                branches
                    .iter()
                    .all(|(_, block)| Self::block_diverges(block))
                    && Self::block_diverges(else_branch)
            }
            TypedExprKind::Match { arms, .. } => {
                !arms.is_empty() && arms.iter().all(|arm| Self::block_diverges(&arm.body))
            }
            _ => false,
        }
    }

    /// Type-check a block, returning typed statements plus per-statement traces.
    fn infer_block(
        &mut self,
        env: &mut TypeEnv,
        block: &Block,
        ctx: &mut FunctionCtx,
        treat_tail_as_return: bool,
    ) -> Result<(TypedBlock, Vec<InferenceTree>), TypeError> {
        env.push_scope();
        let mut typed_statements = Vec::with_capacity(block.statements.len());
        let mut traces = Vec::with_capacity(block.statements.len() + 1);
        for statement in &block.statements {
            let (typed, trace) = self.infer_statement(env, &statement.node, ctx)?;
            typed_statements.push(typed);
            traces.push(trace);
        }

        let mut tail_expression = None;
        if let Some(expr) = &block.tail_expression {
            let (mut typed_expr, expr_trace) = self.infer_expr(env, expr, ctx)?;
            let mut children = vec![expr_trace];
            // A tail that returns on every path never produces the function's
            // value, so its own type can't contradict the return type.
            if treat_tail_as_return && !Self::expr_diverges(&typed_expr.node) {
                // An `if` without `else` evaluates to `()`, so in a function
                // that returns a value the real problem is the path where no
                // branch runs. Report it like any other missing return.
                let expected = self.apply_for_display(&ctx.expected_return);
                if let TypedExprKind::If {
                    else_branch: None, ..
                } = &typed_expr.node.kind
                    && expected != Type::unit()
                {
                    let ty = self.format_type(&expected).to_string();
                    return Err(TypeError::new(
                        TypeErrorKind::MissingReturn { expected },
                        expr.span,
                    )
                    .with_primary_message(
                        "this `if` has no `else`, so nothing is returned when no branch runs",
                    )
                    .with_secondary(ctx.return_span, format!("returns `{ty}`"))
                    .with_help(format!("add an `else` that returns or evaluates to `{ty}`")));
                }
                typed_expr = self.coerce(typed_expr, &ctx.expected_return);
                let actual = &typed_expr.node.ty;
                let (_, unify_trace) = self.unify(
                    actual,
                    &ctx.expected_return,
                    expr.span,
                    ctx.return_span,
                    TypeErrorKind::ReturnMismatch {
                        expected: self.apply_for_display(&ctx.expected_return),
                        found: self.apply_for_display(actual),
                    },
                )?;
                children.push(unify_trace);
            }

            let label = if treat_tail_as_return {
                "T-ReturnTail"
            } else {
                "T-Tail"
            };
            let subject = self.maybe_string(|| self.format_expr_src(expr));
            let result = self.maybe_string(|| self.format_type(&typed_expr.node.ty));
            let tail_trace = self.make_trace(label, None, subject, result, || children);
            traces.push(tail_trace);
            tail_expression = Some(typed_expr);
        }

        env.pop_scope();
        Ok((TypedBlock::new(typed_statements, tail_expression), traces))
    }

    fn lookup_name(
        &mut self,
        env: &TypeEnv,
        name: &ScopedName,
    ) -> Result<(Type, Option<usize>), TypeError> {
        let (last, path) = name.split_last().unwrap();
        if path.is_empty() {
            if let Some(local) = env.get(last.as_str()) {
                return Ok((self.instantiate(&local.scheme), None));
            }
            if let Some(outer) = env.get_captured_outer(last.as_str()) {
                return Err(TypeError::new(
                    TypeErrorKind::EffectHandlerCapture {
                        name: last.to_string(),
                        is_storage: outer.class == BindingClass::Storage,
                    },
                    last.span,
                )
                .with_primary_message("accessed inside effect handler")
                .with_secondary(outer.decl_span, "declared outside the effect handler here"));
            }
        }

        let ns = env.root.get_child(path)?;
        if let Some(constant) = ns.constants.get(last.as_str()) {
            Ok((
                Self::refresh_type_params(
                    &mut self.next_type_var,
                    &constant.ty,
                    &constant.type_params,
                ),
                Some(constant.variant),
            ))
        } else {
            Err(TypeError::new(
                TypeErrorKind::UnknownName {
                    name: last.to_string(),
                },
                last.span,
            ))
        }
    }

    /// Type-check an expression, returning the typed node and corresponding trace tree.
    fn infer_expr(
        &mut self,
        env: &mut TypeEnv,
        expr: &Spanned<Expr>,
        ctx: &mut FunctionCtx,
    ) -> Result<(Spanned<TypedExpr>, InferenceTree), TypeError> {
        let borrowed = mem::take(&mut self.borrowed_operand);
        let env_context = self.maybe_string(|| self.format_env(env));
        let subject_repr = self.maybe_string(|| self.format_expr_src(expr));
        match &expr.node {
            Expr::Literal(lit) => {
                let (ty, kind, rule) = match lit {
                    Literal::Integer(value) => {
                        let ty = self.fresh_int_var();
                        if let Type::Var(id) = &ty {
                            self.int_literal_values
                                .insert(*id, PendingIntLiteral::new(value.clone(), expr.span));
                        }
                        (
                            ty,
                            TypedExprKind::Literal(Literal::Integer(value.clone())),
                            "T-Int",
                        )
                    }
                    Literal::Boolean(value) => (
                        Type::bool(),
                        TypedExprKind::Literal(Literal::Boolean(*value)),
                        "T-Bool",
                    ),
                    Literal::Unit => (
                        Type::unit(),
                        TypedExprKind::Literal(Literal::Unit),
                        "T-Unit",
                    ),
                };
                let result_repr = self.maybe_string(|| self.format_type(&ty));
                let typed = Spanned::new(TypedExpr::new(ty, kind), expr.span);
                let tree = self.make_trace(
                    rule,
                    env_context.clone(),
                    subject_repr.clone(),
                    result_repr,
                    Vec::new,
                );
                Ok((typed, tree))
            }
            Expr::ScopedName(name) => {
                let (ty, constant) = self.lookup_name(env, name)?;
                if !borrowed
                    && let [solo] = &name[..]
                    && let Some(binding) = env.get(solo.as_str())
                    && self.borrowed_holders.contains(&binding.decl_span)
                {
                    return Err(TypeError::new(
                        TypeErrorKind::BorrowedHolderByValue {
                            name: solo.to_string(),
                        },
                        expr.span,
                    ));
                }
                let result_repr = self.maybe_string(|| self.format_type(&ty));
                let typed = Spanned::new(
                    TypedExpr::new(
                        ty,
                        TypedExprKind::ScopedName {
                            name: name.clone(),
                            constant,
                        },
                    ),
                    expr.span,
                );
                let tree = self.make_trace(
                    "T-Var",
                    env_context.clone(),
                    subject_repr.clone(),
                    result_repr,
                    Vec::new,
                );
                Ok((typed, tree))
            }
            Expr::Unary { op, expr: inner } => {
                let (typed_inner, inner_trace) = self.infer_expr(env, inner, ctx)?;
                let check = match op {
                    UnaryOp::Negate => {
                        let inner_ty = self.apply(&typed_inner.node.ty);
                        match &inner_ty {
                            Type::Int(w) if w.is_signed() => {
                                // Concrete signed int type — OK
                                let subject =
                                    self.maybe_string(|| self.format_type(&inner_ty).to_string());
                                let result = self.maybe_string(|| "ok (signed int)".to_string());
                                self.make_trace("Check-Negate", None, subject, result, Vec::new)
                            }
                            Type::Int(w) => {
                                // Unsigned int — error
                                return Err(Self::unsigned_negation_error(*w, inner.span));
                            }
                            Type::Var(id) if self.int_vars.contains(id) => {
                                // Int-constrained var (polymorphic literal) — allow for now,
                                // signedness is checked in `settle_int_vars`
                                self.negated_int_vars.push((*id, inner.span));
                                // `-128` is one literal for range checking. Only
                                // when written directly: in `-x`, `x`'s var may
                                // belong to a literal that must fit unnegated.
                                if let Expr::Literal(Literal::Integer(_)) = &inner.node
                                    && let Some(literal) = self.int_literal_values.get_mut(id)
                                {
                                    literal.negated = true;
                                    literal.span = expr.span;
                                }
                                let subject =
                                    self.maybe_string(|| self.format_type(&inner_ty).to_string());
                                let result = self.maybe_string(|| "ok (int var)".to_string());
                                self.make_trace("Check-Negate", None, subject, result, Vec::new)
                            }
                            _ => {
                                return Err(TypeError::new(
                                    TypeErrorKind::UnaryMismatch {
                                        op: *op,
                                        found: inner_ty,
                                    },
                                    inner.span,
                                ));
                            }
                        }
                    }
                    UnaryOp::Not => self.require_is(
                        &typed_inner.node.ty,
                        &Type::bool(),
                        inner.span,
                        inner.span,
                        TypeErrorKind::UnaryMismatch {
                            op: *op,
                            found: self.apply_for_display(&typed_inner.node.ty),
                        },
                    )?,
                };

                let typed = Spanned::new(
                    TypedExpr::new(
                        typed_inner.node.ty.clone(),
                        TypedExprKind::Unary {
                            op: *op,
                            expr: Box::new(typed_inner.clone()),
                        },
                    ),
                    expr.span,
                );

                let rule = match op {
                    UnaryOp::Negate => "T-Unary-Neg",
                    UnaryOp::Not => "T-Unary-Not",
                };

                let result_repr = self.maybe_string(|| self.format_type(&typed.node.ty));
                let tree = self.make_trace(
                    rule,
                    env_context.clone(),
                    subject_repr.clone(),
                    result_repr,
                    || vec![inner_trace, check],
                );

                Ok((typed, tree))
            }
            Expr::Binary { op, left, right } => {
                let (typed_left, left_trace) = self.infer_expr(env, left, ctx)?;
                let (typed_right, right_trace) = self.infer_expr(env, right, ctx)?;
                let left_ty = self.apply(&typed_left.node.ty);
                let right_ty = self.apply(&typed_right.node.ty);
                let left_label_span = self.label_span_for_expr(left);
                let right_label_span = self.label_span_for_expr(right);

                let mut children = vec![left_trace, right_trace];
                let expr_type = match op {
                    BinaryOp::Add
                    | BinaryOp::Subtract
                    | BinaryOp::Multiply
                    | BinaryOp::Divide
                    | BinaryOp::Remainder
                    | BinaryOp::BitAnd
                    | BinaryOp::BitXor
                    | BinaryOp::BitOr
                    | BinaryOp::ShiftLeft
                    | BinaryOp::ShiftRight => {
                        let both_int = self.is_int_like(&left_ty) && self.is_int_like(&right_ty);
                        if !both_int {
                            let left_display = self.apply_for_display(&typed_left.node.ty);
                            let right_display = self.apply_for_display(&typed_right.node.ty);
                            return Err(TypeError::new(
                                TypeErrorKind::BinaryOperandMismatch {
                                    op: *op,
                                    left: left_display.clone(),
                                    right: right_display.clone(),
                                },
                                left_label_span,
                            )
                            .with_primary_message(format!(
                                "has type `{}`",
                                left_display.compact_display()
                            ))
                            .with_secondary(
                                right_label_span,
                                format!("has type `{}`", right_display.compact_display()),
                            ));
                        }

                        // Unify left and right to ensure same int width
                        let (unified_ty, unify_trace) = self.unify(
                            &left_ty,
                            &right_ty,
                            left_label_span,
                            right_label_span,
                            TypeErrorKind::BinaryOperandMismatch {
                                op: *op,
                                left: self.apply_for_display(&typed_left.node.ty),
                                right: self.apply_for_display(&typed_right.node.ty),
                            },
                        )?;
                        children.push(unify_trace);
                        unified_ty
                    }
                    BinaryOp::Less
                    | BinaryOp::LessEqual
                    | BinaryOp::Greater
                    | BinaryOp::GreaterEqual => {
                        let comparison = self.require_numeric_or_bool_pair(
                            op,
                            &typed_left,
                            left_label_span,
                            &typed_right,
                            right_label_span,
                        )?;
                        children.push(comparison);
                        Type::bool()
                    }
                    BinaryOp::Equal | BinaryOp::NotEqual => {
                        let check = self.require_same_primitive(
                            op,
                            &typed_left,
                            left_label_span,
                            &typed_right,
                            right_label_span,
                        )?;
                        children.push(check);
                        Type::bool()
                    }
                    BinaryOp::And | BinaryOp::Or => {
                        let both_bool =
                            matches!(&left_ty, Type::Bool) && matches!(&right_ty, Type::Bool);
                        if !both_bool {
                            let left_display = self.apply_for_display(&typed_left.node.ty);
                            let right_display = self.apply_for_display(&typed_right.node.ty);
                            return Err(TypeError::new(
                                TypeErrorKind::BinaryOperandMismatch {
                                    op: *op,
                                    left: left_display.clone(),
                                    right: right_display.clone(),
                                },
                                left_label_span,
                            )
                            .with_primary_message(format!(
                                "has type `{}`",
                                left_display.compact_display()
                            ))
                            .with_secondary(
                                right_label_span,
                                format!("has type `{}`", right_display.compact_display()),
                            ));
                        }

                        children.push(self.require_is(
                            &typed_left.node.ty,
                            &Type::bool(),
                            left_label_span,
                            left_label_span,
                            TypeErrorKind::BinaryOperandMismatch {
                                op: *op,
                                left: self.apply_for_display(&typed_left.node.ty),
                                right: self.apply_for_display(&typed_right.node.ty),
                            },
                        )?);
                        children.push(self.require_is(
                            &typed_right.node.ty,
                            &Type::bool(),
                            right_label_span,
                            right_label_span,
                            TypeErrorKind::BinaryOperandMismatch {
                                op: *op,
                                left: self.apply_for_display(&typed_left.node.ty),
                                right: self.apply_for_display(&typed_right.node.ty),
                            },
                        )?);
                        Type::bool()
                    }
                };

                let typed = Spanned::new(
                    TypedExpr::new(
                        expr_type.clone(),
                        TypedExprKind::Binary {
                            op: *op,
                            left: Box::new(typed_left),
                            right: Box::new(typed_right),
                        },
                    ),
                    expr.span,
                );

                let rule = match op {
                    BinaryOp::Add => "T-Bin-Add",
                    BinaryOp::Subtract => "T-Bin-Sub",
                    BinaryOp::Multiply => "T-Bin-Mul",
                    BinaryOp::Divide => "T-Bin-Div",
                    BinaryOp::Remainder => "T-Bin-Rem",
                    BinaryOp::ShiftLeft => "T-Bin-Shl",
                    BinaryOp::ShiftRight => "T-Bin-Shr",
                    BinaryOp::BitAnd => "T-Bin-BitAnd",
                    BinaryOp::BitXor => "T-Bin-BitXor",
                    BinaryOp::BitOr => "T-Bin-BitOr",
                    BinaryOp::Less => "T-Bin-Lt",
                    BinaryOp::LessEqual => "T-Bin-Le",
                    BinaryOp::Greater => "T-Bin-Gt",
                    BinaryOp::GreaterEqual => "T-Bin-Ge",
                    BinaryOp::Equal => "T-Bin-Eq",
                    BinaryOp::NotEqual => "T-Bin-Neq",
                    BinaryOp::And => "T-Bin-And",
                    BinaryOp::Or => "T-Bin-Or",
                };

                let result_repr = self.maybe_string(|| self.format_type(&typed.node.ty));
                let tree = self.make_trace(
                    rule,
                    env_context.clone(),
                    subject_repr.clone(),
                    result_repr,
                    || children,
                );

                Ok((typed, tree))
            }
            Expr::Grouping(inner) => {
                self.borrowed_operand = borrowed;
                let (typed_inner, inner_trace) = self.infer_expr(env, inner, ctx)?;
                let typed = Spanned::new(
                    TypedExpr::new(
                        typed_inner.node.ty.clone(),
                        TypedExprKind::Grouping(Box::new(typed_inner)),
                    ),
                    expr.span,
                );
                let result_repr = self.maybe_string(|| self.format_type(&typed.node.ty));
                let tree =
                    self.make_trace("T-Group", env_context, subject_repr, result_repr, || {
                        vec![inner_trace]
                    });
                Ok((typed, tree))
            }
            Expr::Tuple(items) => {
                let mut typed_items = Vec::with_capacity(items.len());
                let mut item_tys = Vec::with_capacity(items.len());
                let mut children = Vec::with_capacity(items.len());
                for item in items {
                    let (typed_item, item_trace) = self.infer_expr(env, item, ctx)?;
                    item_tys.push(typed_item.node.ty.clone());
                    typed_items.push(typed_item);
                    children.push(item_trace);
                }
                let ty = Type::Tuple(Arc::new(item_tys));
                let result_repr = self.maybe_string(|| self.format_type(&ty));
                let typed = Spanned::new(
                    TypedExpr::new(ty, TypedExprKind::Tuple(typed_items)),
                    expr.span,
                );
                let tree =
                    self.make_trace("T-Tuple", env_context, subject_repr, result_repr, || {
                        children
                    });
                Ok((typed, tree))
            }
            Expr::StructConstructor { name, fields } => {
                let mut info = self.lookup_struct_info(env, name)?.clone();
                info.ty =
                    Self::refresh_type_params(&mut self.next_type_var, &info.ty, &info.type_params);
                let mut expected = info
                    .fields()
                    .iter()
                    .map(|field| (field.name.to_string(), (&field.ty, field.name.span)))
                    .collect::<HashMap<_, _>>();
                let mut typed_fields = Vec::with_capacity(fields.len());
                let mut children = Vec::new();
                let mut seen = HashMap::new();

                for field in fields {
                    if let Some(previous_span) = seen.get(&field.name.name) {
                        return Err(TypeError::new(
                            TypeErrorKind::DuplicateStructLiteralField {
                                field_name: field.name.name.clone(),
                            },
                            field.name.span(),
                        )
                        .with_primary_message("duplicate")
                        .with_secondary(*previous_span, "first used here"));
                    }
                    seen.insert(field.name.name.clone(), field.name.span());

                    let (expected_ty, _) = expected.remove(&field.name.name).ok_or_else(|| {
                        TypeError::new(
                            TypeErrorKind::UnknownStructField {
                                struct_name: name.last().unwrap().to_string(),
                                field_name: field.name.name.clone(),
                            },
                            field.name.span(),
                        )
                    })?;

                    let (typed_value, value_trace) = self.infer_expr(env, &field.value, ctx)?;
                    let actual_ty = &typed_value.node.ty;
                    let (_, unify_trace) = self.unify(
                        actual_ty,
                        expected_ty,
                        field.value.span,
                        field.name.span_or(field.value.span),
                        TypeErrorKind::GeneralMismatch {
                            expected: expected_ty.clone(),
                            found: self.apply_for_display(actual_ty),
                        },
                    )?;
                    children.push(value_trace);
                    children.push(unify_trace);

                    typed_fields.push(TypedStructFieldInitializer {
                        name: field.name.clone(),
                        value: typed_value,
                    });
                }

                if let Some((field_name, _)) = expected.into_iter().next() {
                    return Err(TypeError::new(
                        TypeErrorKind::MissingStructField {
                            struct_name: name.last().unwrap().to_string(),
                            field_name,
                        },
                        name.last().unwrap().span(),
                    ));
                }

                let typed = Spanned::new(
                    TypedExpr::new(
                        Self::refresh_type_params(
                            &mut self.next_type_var,
                            &info.ty,
                            &info.type_params,
                        ),
                        TypedExprKind::StructConstructor {
                            name: name.clone(),
                            enum_variant: info.enum_variant,
                            fields: typed_fields,
                        },
                    ),
                    expr.span,
                );
                let result_repr = self.maybe_string(|| self.format_type(&typed.node.ty));
                let tree = self.make_trace(
                    "T-StructLit",
                    env_context,
                    subject_repr,
                    result_repr,
                    || children,
                );
                Ok((typed, tree))
            }
            Expr::FieldAccess { target, field } => {
                // B6: method access on UTXO/Token/ABI handles is only valid as
                // the callee of a call expression, not as a standalone field value.
                self.infer_field_access(env, expr, target, field, ctx, false)
            }
            Expr::Block(block) => {
                let (typed_block, block_traces) = self.infer_block(env, block, ctx, false)?;
                let unit_result = self.maybe_string(|| "()".to_string());
                let tree = self.make_trace(
                    "T-Block",
                    env_context.clone(),
                    subject_repr.clone(),
                    unit_result,
                    || block_traces,
                );
                let ty = typed_block
                    .tail_expression
                    .as_ref()
                    .map_or(Type::Unit, |tail| tail.node.ty.clone());
                Ok((
                    Spanned::new(
                        TypedExpr::new(ty, TypedExprKind::Block(Box::new(typed_block))),
                        expr.span,
                    ),
                    tree,
                ))
            }
            Expr::If {
                branches,
                else_branch,
            } => {
                let mut children = Vec::new();
                let mut typed_branches = Vec::with_capacity(branches.len());
                // The branches' type so far, and the branch it came from.
                let mut result: Option<(Type, Span)> = None;

                for (condition, then_branch) in branches {
                    let typed_condition = match condition {
                        IfCondition::Bool(condition) => {
                            let (typed_condition, cond_trace) =
                                self.infer_expr(env, condition, ctx)?;
                            children.push(cond_trace);
                            let bool_check = self.require_bool(
                                &typed_condition.node.ty,
                                condition.span,
                                ConditionContext::If,
                            )?;
                            children.push(bool_check);
                            TypedIfCondition::Bool(typed_condition)
                        }
                        IfCondition::Is { name, abi_name } => {
                            let binding = match env.get(&name.name) {
                                Some(binding) => binding,
                                None => {
                                    if let Some(outer) = env.get_captured_outer(&name.name) {
                                        return Err(TypeError::new(
                                            TypeErrorKind::EffectHandlerCapture {
                                                name: name.name.clone(),
                                                is_storage: outer.class == BindingClass::Storage,
                                            },
                                            name.span(),
                                        )
                                        .with_primary_message("accessed inside effect handler")
                                        .with_secondary(
                                            outer.decl_span,
                                            "declared outside the effect handler here",
                                        ));
                                    }
                                    return Err(TypeError::new(
                                        TypeErrorKind::UnknownName {
                                            name: name.name.clone(),
                                        },
                                        name.span(),
                                    ));
                                }
                            };
                            let var_ty = self.apply(&binding.scheme.ty);

                            match &var_ty {
                                Type::UtxoAny | Type::Utxo(_) => {}
                                _ => {
                                    return Err(TypeError::new(
                                        TypeErrorKind::IsCheckRequiresUtxo {
                                            name: name.name.clone(),
                                            found: self.apply_for_display(&var_ty),
                                        },
                                        name.span(),
                                    ));
                                }
                            }

                            let abi = env.root.get_abi(abi_name)?.clone();
                            let var_name_str = name.name.clone();
                            let abi_name_str = abi_name.name.clone();

                            // Push a scope with the narrowed type and set up
                            // linearity tracking (shared across aliases and
                            // guarded against loop reuse) before inferring the block.
                            if self.borrowed_holders.contains(&binding.decl_span) {
                                self.borrowed_holders.push(name.span());
                            }
                            let narrow_id = self.next_abi_narrow_id;
                            self.next_abi_narrow_id += 1;
                            self.abi_call_trackers.insert(
                                narrow_id,
                                AbiCallTracker {
                                    var_name: var_name_str.clone(),
                                    abi_name: abi_name_str,
                                    decl_span: name.span(),
                                    loop_depth: ctx.loop_depth,
                                    first_call_span: None,
                                },
                            );

                            env.push_scope();
                            env.insert(
                                var_name_str,
                                Binding {
                                    decl_span: name.span(),
                                    mutable: false,
                                    scheme: Scheme::monomorphic(Type::Abi(abi.clone())),
                                    class: BindingClass::Local,
                                    visibility: BindingVisibility::Private,
                                    abi_narrow_ids: vec![narrow_id],
                                },
                            );

                            let then_result = self.infer_block(env, then_branch, ctx, false);

                            env.pop_scope();

                            let (typed_then, then_traces) = then_result?;
                            children.extend(then_traces);

                            result = Some(self.merge_if_branch(
                                result,
                                &typed_then,
                                then_branch.span,
                                &mut children,
                            )?);

                            typed_branches.push((
                                TypedIfCondition::Is {
                                    name: name.clone(),
                                    original_type: var_ty,
                                    abi: abi.clone(),
                                    abi_name_span: abi_name.span,
                                },
                                typed_then,
                            ));
                            continue;
                        }
                    };

                    let (typed_then, then_traces) =
                        self.infer_block(env, then_branch, ctx, false)?;
                    children.extend(then_traces);

                    result = Some(self.merge_if_branch(
                        result,
                        &typed_then,
                        then_branch.span,
                        &mut children,
                    )?);

                    typed_branches.push((typed_condition, typed_then));
                }

                let typed_else_block = if let Some(block) = else_branch {
                    let (typed_block, else_traces) = self.infer_block(env, block, ctx, false)?;
                    children.extend(else_traces);
                    result = Some(self.merge_if_branch(
                        result,
                        &typed_block,
                        block.span,
                        &mut children,
                    )?);
                    Some(typed_block)
                } else {
                    None
                };

                let (result_ty, result_span) = result.expect("an `if` has at least one branch");
                // Without an `else`, the `if` evaluates to `()` when no branch
                // runs, so no branch can produce a value.
                let result_ty = if typed_else_block.is_none() {
                    let (merged, unify_trace) = self
                        .unify(
                            &result_ty,
                            &Type::Unit,
                            result_span,
                            expr.span,
                            TypeErrorKind::IfWithoutElseValue,
                        )
                        .map_err(|_| {
                            TypeError::new(TypeErrorKind::IfWithoutElseValue, result_span)
                                .with_primary_message(
                                    "this branch produces a value, but the `if` has no `else`",
                                )
                                .with_help(
                                    "an `if` without `else` evaluates to `()`; add an `else` \
                                     that produces a value too, or `return` this value",
                                )
                        })?;
                    children.push(unify_trace);
                    merged
                } else {
                    result_ty
                };

                let unit_result = self.maybe_string(|| "()".to_string());
                let tree = self.make_trace(
                    "T-If",
                    env_context.clone(),
                    subject_repr.clone(),
                    unit_result,
                    || children,
                );

                Ok((
                    Spanned::new(
                        TypedExpr {
                            ty: result_ty,
                            kind: TypedExprKind::If {
                                branches: typed_branches,
                                else_branch: typed_else_block.map(Box::new),
                            },
                        },
                        expr.span,
                    ),
                    tree,
                ))
            }
            Expr::Match { scrutinee, arms } => {
                let (typed_scrutinee, scrutinee_trace) = self.infer_expr(env, scrutinee, ctx)?;
                let mut children = vec![scrutinee_trace];
                let mut typed_arms = Vec::with_capacity(arms.len());
                let mut result_ty: Option<(Type, Span)> = None;

                for arm in arms {
                    env.push_scope();
                    let arm_result = (|| -> Result<_, TypeError> {
                        let (typed_pattern, mut pattern_traces) = self.infer_pattern(
                            env,
                            &arm.pattern,
                            &typed_scrutinee.node.ty,
                            scrutinee.span,
                            false,
                            BindingVisibility::Private,
                            Some(&typed_scrutinee.node),
                        )?;
                        children.append(&mut pattern_traces);

                        let (typed_block, mut block_traces) =
                            self.infer_block(env, &arm.body, ctx, false)?;
                        children.append(&mut block_traces);
                        Ok((typed_pattern, typed_block))
                    })();
                    env.pop_scope();
                    let (typed_pattern, typed_block) = arm_result?;

                    let arm_ty = typed_block
                        .tail_expression
                        .as_ref()
                        .map_or(&Type::Unit, |expr| &expr.node.ty);

                    let arm_span = arm
                        .body
                        .tail_expression
                        .as_ref()
                        .map(|e| e.span)
                        .unwrap_or(expr.span);

                    result_ty = if let Some((first_ty, first_span)) = result_ty {
                        let (merged, unify_trace) =
                            self.unify_match_arms(arm_ty, &first_ty, arm_span, first_span)?;
                        children.push(unify_trace);
                        Some((merged, first_span))
                    } else {
                        Some((arm_ty.clone(), arm_span))
                    };

                    typed_arms.push(TypedMatchArm {
                        pattern: typed_pattern,
                        body: typed_block,
                    });
                }

                // Check exhaustiveness and redundancy
                let scrutinee_ty = self.apply(&typed_scrutinee.node.ty);
                if let Err(exhaustiveness_errors) =
                    super::exhaustiveness::check_match(&scrutinee_ty, &typed_arms, expr.span)
                {
                    // Return the first exhaustiveness error
                    return Err(exhaustiveness_errors.into_iter().next().unwrap());
                }

                let expr_type = result_ty.map(|(ty, _)| ty).unwrap_or_else(Type::unit);
                let result_repr = self.maybe_string(|| self.format_type(&expr_type));
                let typed = Spanned::new(
                    TypedExpr::new(
                        expr_type,
                        TypedExprKind::Match {
                            scrutinee: Box::new(typed_scrutinee.clone()),
                            arms: typed_arms,
                        },
                    ),
                    expr.span,
                );
                let tree =
                    self.make_trace("T-Match", env_context, subject_repr, result_repr, || {
                        children
                    });
                Ok((typed, tree))
            }
            Expr::Yield { abis } => {
                // Assert that we are inside a `main fn`.
                if !ctx.is_coroutine {
                    return Err(TypeError::new(TypeErrorKind::YieldOutsideMainFn, expr.span));
                }
                // D18: locals live across `yield` are spilled to UTXO storage,
                // so they cannot hold resource handles.
                for (name, binding) in env.live_locals_since(ctx.fn_scope_depth) {
                    let resolved = self.apply(&binding.scheme.ty);
                    if has_handle(&resolved) {
                        return Err(TypeError::new(
                            TypeErrorKind::StorageHandle {
                                owner_kind: "utxo",
                                owner_name: ctx
                                    .owner_utxo
                                    .clone()
                                    .unwrap_or_else(|| "<utxo>".to_owned()),
                                binding_name: name.to_owned(),
                                across_yield: true,
                            },
                            expr.span,
                        )
                        .with_primary_message(format!(
                            "`{name}` holds a handle across this `yield`"
                        ))
                        .with_secondary(binding.decl_span, "handle variable declared here"));
                    }
                    ctx.yield_live_locals.push((
                        name.to_owned(),
                        binding.decl_span,
                        binding.scheme.ty.clone(),
                        expr.span,
                    ));
                }
                // TODO: assert that this utxo impls each abi named
                let abis = abis
                    .iter()
                    .map(|abi| Ok(env.root.get_abi(abi)?.clone()))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok((
                    Spanned::new(
                        TypedExpr::new(Type::Unit, TypedExprKind::Yield { abis }),
                        expr.span,
                    ),
                    Default::default(),
                ))
            }
            Expr::Disclose { expr: inner_expr } => {
                self.borrowed_operand = borrowed;
                let (typed_inner, inner_trace) = self.infer_expr(env, inner_expr, ctx)?;
                let result_ty = &typed_inner.node.ty;

                if self.source_expr_visibility(env, inner_expr) == BindingVisibility::Public {
                    self.warnings.push(
                        TypeWarning::new(TypeWarningKind::UnnecessaryDisclose, expr.span).with_help(
                            "`disclose(...)` is redundant because the wrapped value is already public.",
                        ),
                    );
                }

                let result_repr = self.maybe_string(|| self.format_type(result_ty));
                let typed = Spanned::new(
                    TypedExpr::new(
                        result_ty.clone(),
                        TypedExprKind::Disclose {
                            expr: Box::new(typed_inner),
                        },
                    ),
                    expr.span,
                );
                let tree =
                    self.make_trace("T-Disclose", env_context, subject_repr, result_repr, || {
                        vec![inner_trace]
                    });
                Ok((typed, tree))
            }
            Expr::Call { callee, args } => {
                self.infer_call(env, ctx, expr, callee, args, FunctionKind::Normal)
            }
            Expr::Emit { callee, args } => {
                self.infer_call(env, ctx, expr, callee, args, FunctionKind::Emit)
            }
            Expr::Raise { callee, args } => {
                self.infer_call(env, ctx, expr, callee, args, FunctionKind::Raise)
            }
            Expr::Runtime { callee, args } => {
                self.infer_call(env, ctx, expr, callee, args, FunctionKind::Runtime)
            }
            Expr::Error => {
                let ty: Type = self.fresh_var();
                let subject = self.maybe_string(|| self.format_expr_src(expr));
                let result = self.maybe_string(|| self.format_type(&ty));
                let tree = self.make_trace("T-Error", None, subject, result, Vec::new);
                let typed = Spanned::new(TypedExpr::new(ty, TypedExprKind::Error), expr.span);
                Ok((typed, tree))
            }
        }
    }

    fn infer_field_access(
        &mut self,
        env: &mut TypeEnv,
        expr: &Spanned<Expr>,
        target: &Spanned<Expr>,
        field: &Identifier,
        ctx: &mut FunctionCtx,
        allow_method: bool,
    ) -> Result<(Spanned<TypedExpr>, InferenceTree), TypeError> {
        let env_context = self.maybe_string(|| self.format_env(env));
        let subject_repr = self.maybe_string(|| self.format_expr_src(expr));
        self.borrowed_operand = true;
        let (typed_target, target_trace) = self.infer_expr(env, target, ctx)?;
        let target_ty = self.apply_for_display(&typed_target.node.ty);
        let field_ty = match &target_ty {
            Type::Record(record) => record
                .fields
                .iter()
                .find(|entry| entry.name.as_str() == field.name.as_str())
                .map(|entry| entry.ty.clone())
                .ok_or_else(|| {
                    TypeError::new(
                        TypeErrorKind::FieldAccessUnknownField {
                            field_name: field.name.clone(),
                            ty: target_ty.clone(),
                        },
                        field.span(),
                    )
                })?,
            Type::Abi(abi) if allow_method && *abi == Type::token() => {
                return Err(Self::token_method_not_found(abi.name.as_str(), field));
            }
            Type::Abi(abi) if allow_method => {
                let method = abi
                    .methods
                    .iter()
                    .find(|m| m.name.as_str() == field.name)
                    .map(|method| method.ty.clone())
                    .or_else(|| self.utxo_method(&field.name))
                    .ok_or_else(|| {
                        TypeError::new(
                            TypeErrorKind::AbiMethodNotFound {
                                abi_name: abi.name.to_string(),
                                method_name: field.name.clone(),
                            },
                            field.span(),
                        )
                    })?;
                Type::Function(method)
            }
            Type::UtxoAny if allow_method => {
                let method = self.utxo_method(&field.name).ok_or_else(|| {
                    TypeError::new(
                        TypeErrorKind::AbiMethodNotFound {
                            abi_name: "Utxo".to_owned(),
                            method_name: field.name.clone(),
                        },
                        field.span(),
                    )
                })?;
                Type::Function(method)
            }
            Type::Utxo(utxo) if allow_method => 'method: {
                if let Some(method) = utxo
                    .public_methods
                    .iter()
                    .chain(utxo.always_abis.iter().flat_map(|abi| &abi.methods))
                    .find(|method| method.name.as_str() == field.name)
                    .map(|method| method.ty.clone())
                    .or_else(|| self.utxo_method(&field.name))
                {
                    break 'method Type::Function(method);
                }
                return Err(TypeError::new(
                    TypeErrorKind::AbiMethodNotFound {
                        abi_name: utxo.name.to_string(),
                        method_name: field.name.clone(),
                    },
                    field.span(),
                ));
            }
            Type::Token(token) if allow_method => {
                let Some(method) = token
                    .methods
                    .iter()
                    .find(|method| method.name.as_str() == field.name)
                else {
                    return Err(Self::token_method_not_found(&token.name, field));
                };
                Type::Function(method.ty.clone())
            }
            Type::Abi(abi) => {
                let mut err = TypeError::new(
                    TypeErrorKind::FieldAccessNotStruct {
                        found: target_ty.clone(),
                    },
                    field.span(),
                );
                if *abi != Type::token()
                    && (abi.methods.iter().any(|m| m.name.as_str() == field.name)
                        || self.utxo_method(&field.name).is_some())
                {
                    err = err.with_help(format!(
                        "`{}` is a method on ABI `{}`; call it with `(...)`",
                        field.name, abi.name
                    ));
                }
                return Err(err);
            }
            Type::Utxo(utxo) => {
                let mut err = TypeError::new(
                    TypeErrorKind::FieldAccessNotStruct {
                        found: target_ty.clone(),
                    },
                    field.span(),
                );
                if utxo
                    .public_methods
                    .iter()
                    .chain(utxo.always_abis.iter().flat_map(|abi| &abi.methods))
                    .any(|m| m.name.as_str() == field.name)
                    || self.utxo_method(&field.name).is_some()
                {
                    err = err.with_help(format!(
                        "`{}` is a method on UTXO `{}`; call it with `(...)`",
                        field.name, utxo.name
                    ));
                }
                return Err(err);
            }
            Type::Token(token) => {
                let mut err = TypeError::new(
                    TypeErrorKind::FieldAccessNotStruct {
                        found: target_ty.clone(),
                    },
                    field.span(),
                );
                if token.methods.iter().any(|m| m.name.as_str() == field.name) {
                    err = err.with_help(format!(
                        "`{}` is a method on token `{}`; call it with `(...)`",
                        field.name, token.name
                    ));
                }
                return Err(err);
            }
            _ => {
                return Err(TypeError::new(
                    TypeErrorKind::FieldAccessNotStruct {
                        found: target_ty.clone(),
                    },
                    target.span,
                ));
            }
        };

        if self.in_token_hook
            && let Type::Function(method) = &field_ty
            && let Some(StaticFunction::Named(NameId::UTXO_ATTACH | NameId::UTXO_DETACH)) =
                method.callee
        {
            return Err(TypeError::new(
                TypeErrorKind::TokenHookAttachDetach {
                    method: field.name.clone(),
                },
                field.span(),
            ));
        }

        let result_repr = self.maybe_string(|| self.format_type(&field_ty));
        let typed = Spanned::new(
            TypedExpr::new(
                field_ty,
                TypedExprKind::FieldAccess {
                    target: Box::new(typed_target.clone()),
                    field: field.clone(),
                },
            ),
            expr.span,
        );
        let tree = self.make_trace(
            "T-FieldAccess",
            env_context,
            subject_repr,
            result_repr,
            || vec![target_trace],
        );
        Ok((typed, tree))
    }

    /// Collect all `if x is Abi` narrowing tracker IDs that can flow out of `expr`.
    fn expr_abi_narrow_ids(&self, env: &TypeEnv, expr: &TypedExpr) -> Vec<u64> {
        let mut ids = Vec::new();
        self.collect_expr_abi_narrow_ids(env, expr, &mut ids);
        ids
    }

    fn collect_expr_abi_narrow_ids(&self, env: &TypeEnv, expr: &TypedExpr, out: &mut Vec<u64>) {
        match &expr.kind {
            TypedExprKind::ScopedName { name, .. } if name.len() == 1 => {
                if let Some(binding) = env.get(name[0].as_str()) {
                    for &id in &binding.abi_narrow_ids {
                        if !out.contains(&id) {
                            out.push(id);
                        }
                    }
                }
            }
            TypedExprKind::Block(block) => {
                if let Some(tail) = &block.tail_expression {
                    self.collect_expr_abi_narrow_ids(env, &tail.node, out);
                }
            }
            TypedExprKind::If {
                branches,
                else_branch,
            } => {
                for (_, branch) in branches {
                    if let Some(tail) = &branch.tail_expression {
                        self.collect_expr_abi_narrow_ids(env, &tail.node, out);
                    }
                }
                if let Some(branch) = else_branch
                    && let Some(tail) = &branch.tail_expression
                {
                    self.collect_expr_abi_narrow_ids(env, &tail.node, out);
                }
            }
            TypedExprKind::Match { arms, .. } => {
                for arm in arms {
                    if let Some(tail) = &arm.body.tail_expression {
                        self.collect_expr_abi_narrow_ids(env, &tail.node, out);
                    }
                }
            }
            _ => {}
        }
    }

    fn infer_call(
        &mut self,
        env: &mut TypeEnv,
        ctx: &mut FunctionCtx,
        expr: &Spanned<Expr>,
        callee: &Spanned<Expr>,
        args: &Arguments,
        used_kind: FunctionKind,
    ) -> Result<(Spanned<TypedExpr>, InferenceTree), TypeError> {
        let mut peeled_callee = callee;
        while let Expr::Grouping(inner) = &peeled_callee.node {
            peeled_callee = inner;
        }
        let (typed_callee, callee_trace) = match &peeled_callee.node {
            Expr::FieldAccess { target, field } => {
                self.infer_field_access(env, peeled_callee, target, field, ctx, true)?
            }
            _ => self.infer_expr(env, callee, ctx)?,
        };
        let callee_ty = self.apply_for_display(&typed_callee.node.ty);
        let callee_name = callee.node.name().unwrap_or("<anonymous>");

        let Type::Function(func) = callee_ty else {
            return Err(TypeError::new(
                TypeErrorKind::NotAFunction { found: callee_ty },
                callee.span,
            ));
        };

        // Check kind: `event` requires `emit`; `effect` requires `raise`; runtime fns require `runtime`
        if used_kind != func.kind {
            if used_kind == FunctionKind::Normal {
                // Called without keyword, a keyword is required
                return Err(TypeError::new(
                    TypeErrorKind::EmitRaiseRuntimeNeeded {
                        function_name: callee_name.to_owned(),
                        needed_keyword: func.kind,
                    },
                    callee.span,
                ));
            } else if func.kind == FunctionKind::Normal {
                // Called with a keyword, but the function is normal
                return Err(TypeError::new(
                    TypeErrorKind::EmitRaiseRuntimeUnneeded {
                        function_name: callee_name.to_owned(),
                        unneeded_keyword: used_kind,
                    },
                    callee.span,
                ));
            } else {
                // Total mismatch
                return Err(TypeError::new(
                    TypeErrorKind::EmitRaiseRuntimeMismatch {
                        function_name: callee_name.to_owned(),
                        needed_keyword: func.kind,
                        wrong_keyword: used_kind,
                    },
                    callee.span,
                ));
            }
        }

        // D17: enforce the linear one-method-call constraint on narrowed ABI
        // handles, tracking through aliases and rejecting loop reuse without
        // re-checking `if x is Abi` inside the loop.
        if !matches!(
            func.callee,
            Some(StaticFunction::Named(
                NameId::UTXO_ATTACH | NameId::UTXO_DETACH
            ))
        ) && let TypedExprKind::FieldAccess { target, .. } = &typed_callee.node.kind
            && let Type::Abi(_) = &target.node.ty
        {
            for narrow_id in self.expr_abi_narrow_ids(env, &target.node) {
                if let Some(tracker) = self.abi_call_trackers.get_mut(&narrow_id) {
                    if tracker.loop_depth < ctx.loop_depth {
                        return Err(TypeError::new(
                            TypeErrorKind::LinearMethodCallViolation {
                                var_name: tracker.var_name.clone(),
                                abi_name: tracker.abi_name.clone(),
                            },
                            expr.span,
                        )
                        .with_primary_message("method call on narrowed variable inside a loop")
                        .with_secondary(tracker.decl_span, "narrowed outside the loop here")
                        .with_help(format!(
                            "re-check `if {} is {}` inside the loop before calling a method",
                            tracker.var_name, tracker.abi_name
                        )));
                    }
                    if let Some(first_span) = tracker.first_call_span {
                        return Err(TypeError::new(
                            TypeErrorKind::LinearMethodCallViolation {
                                var_name: tracker.var_name.clone(),
                                abi_name: tracker.abi_name.clone(),
                            },
                            expr.span,
                        )
                        .with_secondary(first_span, "first method call here"));
                    }
                    tracker.first_call_span = Some(expr.span);
                }
            }
        }

        if args.len() != func.params.len() {
            return Err(TypeError::new(
                TypeErrorKind::ArityMismatch {
                    expected: func.params.len(),
                    found: args.len(),
                },
                expr.span,
            ));
        }

        let mut children = vec![callee_trace];
        let mut typed_args = Vec::with_capacity(args.len());

        for (index, (arg, param)) in args.iter().zip(func.params.iter()).enumerate() {
            self.borrowed_operand =
                func.callee == Some(StaticFunction::Downcast) && param.ty == Type::UtxoAny;
            let (typed_arg, arg_trace) = self.infer_expr(env, arg, ctx)?;
            let typed_arg = self.coerce(typed_arg, &param.ty);
            let actual_ty = &typed_arg.node.ty;

            let (_, unify_trace) = self
                .unify(
                    actual_ty,
                    &param.ty,
                    arg.span,
                    arg.span,
                    TypeErrorKind::ArgumentTypeMismatch {
                        expected: param.ty.clone(),
                        found: self.apply_for_display(actual_ty),
                        position: index + 1,
                    },
                )
                .map_err(|error| {
                    if param.ty_span != DUMMY_SPAN
                        && matches!(*error, TypeErrorKind::ArgumentTypeMismatch { .. })
                    {
                        error.with_secondary(
                            param.ty_span,
                            format!("parameter expects `{}`", param.ty.compact_display()),
                        )
                    } else {
                        error
                    }
                })?;

            children.push(arg_trace);
            children.push(unify_trace);
            typed_args.push(typed_arg);
        }

        let kind = if func.callee == Some(StaticFunction::Downcast) {
            let [expr] = <[_; 1]>::try_from(typed_args).expect("`downcast` takes one argument");
            TypedExprKind::Downcast {
                expr: Box::new(expr),
            }
        } else {
            TypedExprKind::Call {
                callee: Box::new(typed_callee),
                args: typed_args,
            }
        };
        let typed = Spanned::new(TypedExpr::new(func.result.clone(), kind), callee.span);

        let result_repr = self.maybe_string(|| self.format_type(&func.result));

        let env_context = self.maybe_string(|| self.format_env(env));
        let subject_repr = self.maybe_string(|| self.format_expr_src(expr));
        let tree = self.make_trace("T-Call", env_context, subject_repr, result_repr, || {
            children
        });

        Ok((typed, tree))
    }

    /// Perform type coercions when passing parameters.
    ///
    /// Upcasts:
    /// * all `utxo Foo` types to the `Utxo` type.
    ///
    /// Applied at locations with known expected types, so inference is mostly strict.
    /// (arguments, annotated bindings, assignments, returns)
    /// rather than inside unification, so inference stays strict everywhere else.
    fn coerce(&self, typed: Spanned<TypedExpr>, expected: &Type) -> Spanned<TypedExpr> {
        let span = typed.span;
        match (self.apply(expected), self.apply(&typed.node.ty)) {
            (Type::UtxoAny, Type::Utxo(_)) => Spanned::new(
                TypedExpr::new(
                    expected.clone(),
                    TypedExprKind::Upcast {
                        expr: Box::new(typed),
                    },
                ),
                span,
            ),
            (Type::Abi(abi), Type::Token(token)) if token.abis.contains(&abi) => Spanned::new(
                TypedExpr::new(
                    expected.clone(),
                    TypedExprKind::Upcast {
                        expr: Box::new(typed),
                    },
                ),
                span,
            ),
            _ => typed,
        }
    }

    fn private_parameter_rhs_name(
        &self,
        env: &TypeEnv,
        expr: &Spanned<Expr>,
        ctx: &FunctionCtx,
    ) -> Option<String> {
        let Expr::ScopedName(name) = &expr.node else {
            return None;
        };
        let [solo] = &name[..] else { return None };
        let binding = env.get(solo.as_str())?;
        if ctx.private_param_decl_spans.contains(&binding.decl_span) {
            Some(solo.to_string())
        } else {
            None
        }
    }

    #[allow(clippy::only_used_in_recursion)]
    fn source_expr_visibility(&self, env: &TypeEnv, expr: &Spanned<Expr>) -> BindingVisibility {
        match &expr.node {
            Expr::Literal(_) => BindingVisibility::Public,
            Expr::ScopedName(name) => {
                if name.len() == 1 {
                    env.get(name[0].as_str())
                        .map(|binding| binding.visibility)
                        .unwrap_or(BindingVisibility::Private)
                } else {
                    BindingVisibility::Private
                }
            }
            Expr::Unary { expr, .. } | Expr::Grouping(expr) => {
                self.source_expr_visibility(env, expr)
            }
            Expr::Binary { left, right, .. } => {
                if self.source_expr_visibility(env, left) == BindingVisibility::Public
                    && self.source_expr_visibility(env, right) == BindingVisibility::Public
                {
                    BindingVisibility::Public
                } else {
                    BindingVisibility::Private
                }
            }
            Expr::StructConstructor { fields, .. } => {
                if fields.iter().all(|field| {
                    self.source_expr_visibility(env, &field.value) == BindingVisibility::Public
                }) {
                    BindingVisibility::Public
                } else {
                    BindingVisibility::Private
                }
            }
            Expr::Tuple(items) => {
                if items
                    .iter()
                    .all(|item| self.source_expr_visibility(env, item) == BindingVisibility::Public)
                {
                    BindingVisibility::Public
                } else {
                    BindingVisibility::Private
                }
            }
            Expr::FieldAccess { target, .. } => self.source_expr_visibility(env, target),
            Expr::Disclose { .. } => BindingVisibility::Public,
            Expr::Call { .. } => BindingVisibility::Private,
            Expr::Block(_)
            | Expr::If { .. }
            | Expr::Match { .. }
            | Expr::Emit { .. }
            | Expr::Raise { .. }
            | Expr::Runtime { .. }
            | Expr::Error
            | Expr::Yield { .. } => BindingVisibility::Private,
        }
    }

    fn type_from_annotation(
        &mut self,
        env: &TypeEnv,
        annotation: &TypeAnnotation,
    ) -> Result<Type, TypeError> {
        let (name, generics) = match annotation {
            TypeAnnotation::Named { name, generics } => (name, generics),
            TypeAnnotation::Tuple { items, .. } => {
                let item_tys: Vec<Type> = items
                    .iter()
                    .map(|item| self.type_from_annotation(env, item))
                    .collect::<Result<_, _>>()?;
                return Ok(Type::Tuple(Arc::new(item_tys)));
            }
        };

        // Resolve each generic arg (done first for lifetime reasons).
        let type_args: Vec<Type> = generics
            .iter()
            .map(|g| self.type_from_annotation(env, g))
            .collect::<Result<_, _>>()?;

        // Look up type information.
        let (last, path) = name.split_last().unwrap();
        let ns = env.root.get_child(path)?;
        let Some(entry) = ns.types.get(last.as_str()) else {
            return Err(TypeError::new(
                TypeErrorKind::UnknownTypeAnnotation {
                    name: last.to_string(),
                },
                annotation.name_span(),
            ));
        };

        // Check generic arity match.
        if entry.type_params.len() != generics.len() {
            return Err(TypeError::new(
                TypeErrorKind::WrongGenericArity {
                    type_name: last.to_string(),
                    expected: entry.type_params.len(),
                    found: generics.len(),
                },
                annotation.name_span(),
            ));
        }

        // Apply generics if needed.
        if entry.type_params.is_empty() {
            Ok(entry.ty.clone())
        } else {
            Ok(Self::apply_type_args(
                &entry.ty,
                &entry.type_params,
                &type_args,
            ))
        }
    }

    /// Ensure a type is boolean, emitting a trace entry describing the check.
    fn require_bool(
        &mut self,
        ty: &Type,
        span: Span,
        context: ConditionContext,
    ) -> Result<InferenceTree, TypeError> {
        let applied = self.apply_for_display(ty);
        if matches!(&applied, Type::Bool) {
            let subject = self.maybe_string(|| self.format_type(&applied));
            Ok(self.make_trace(
                "Check-Bool",
                None,
                subject,
                Some("ok".to_string()),
                Vec::new,
            ))
        } else {
            Err(TypeError::new(
                TypeErrorKind::ConditionNotBool {
                    context,
                    found: applied,
                },
                span,
            ))
        }
    }

    /// Unify two types, capturing the resulting unification step in the trace.
    fn require_is(
        &mut self,
        actual: &Type,
        expected: &Type,
        left_span: Span,
        right_span: Span,
        kind: TypeErrorKind,
    ) -> Result<InferenceTree, TypeError> {
        let (_, tree) = self.unify(actual, expected, left_span, right_span, kind)?;
        Ok(tree)
    }

    /// Ensure comparison operands are either both integers or both booleans.
    fn require_numeric_or_bool_pair(
        &mut self,
        op: &BinaryOp,
        left: &Spanned<TypedExpr>,
        left_span: Span,
        right: &Spanned<TypedExpr>,
        right_span: Span,
    ) -> Result<InferenceTree, TypeError> {
        let left_ty = self.apply(&left.node.ty);
        let right_ty = self.apply(&right.node.ty);

        let both_int = self.is_int_like(&left_ty) && self.is_int_like(&right_ty);

        if both_int {
            // Unify to ensure same int width
            let (unified_ty, unify_trace) = self.unify(
                &left_ty,
                &right_ty,
                left_span,
                right_span,
                TypeErrorKind::BinaryOperandMismatch {
                    op: *op,
                    left: self.apply_for_display(&left.node.ty),
                    right: self.apply_for_display(&right.node.ty),
                },
            )?;
            let subject = self.maybe_string(|| {
                format!(
                    "{} vs {}",
                    self.format_type(&left_ty),
                    self.format_type(&unified_ty)
                )
            });
            let result = self.maybe_string(|| "ok (int)".to_string());
            Ok(self.make_trace("Check-Compare", None, subject, result, || vec![unify_trace]))
        } else if matches!(&left_ty, Type::Bool) && matches!(&right_ty, Type::Bool) {
            let subject = self.maybe_string(|| {
                format!(
                    "{} vs {}",
                    self.format_type(&left_ty),
                    self.format_type(&right_ty)
                )
            });
            let result = self.maybe_string(|| "ok (bool)".to_string());
            Ok(self.make_trace("Check-Compare", None, subject, result, Vec::new))
        } else {
            let left_display = self.apply_for_display(&left.node.ty);
            let right_display = self.apply_for_display(&right.node.ty);
            Err(TypeError::new(
                TypeErrorKind::BinaryOperandMismatch {
                    op: *op,
                    left: left_display.clone(),
                    right: right_display.clone(),
                },
                left_span,
            )
            .with_primary_message(format!("has type `{}`", left_display.compact_display()))
            .with_secondary(
                right_span,
                format!("has type `{}`", right_display.compact_display()),
            ))
        }
    }

    /// Ensure equality operands share the same primitive type.
    fn require_same_primitive(
        &mut self,
        op: &BinaryOp,
        left: &Spanned<TypedExpr>,
        left_span: Span,
        right: &Spanned<TypedExpr>,
        right_span: Span,
    ) -> Result<InferenceTree, TypeError> {
        let left_ty = self.apply(&left.node.ty);
        let right_ty = self.apply(&right.node.ty);

        let both_int = self.is_int_like(&left_ty) && self.is_int_like(&right_ty);

        if both_int {
            // Unify to ensure same int width
            let (unified_ty, unify_trace) = self.unify(
                &left_ty,
                &right_ty,
                left_span,
                right_span,
                TypeErrorKind::BinaryOperandMismatch {
                    op: *op,
                    left: self.apply_for_display(&left.node.ty),
                    right: self.apply_for_display(&right.node.ty),
                },
            )?;
            let subject = self.maybe_string(|| {
                format!(
                    "{} vs {}",
                    self.format_type(&left_ty),
                    self.format_type(&unified_ty)
                )
            });
            let result = self.maybe_string(|| "ok".to_string());
            Ok(self.make_trace("Check-Eq", None, subject, result, || vec![unify_trace]))
        } else if matches!(&left_ty, Type::Bool) && matches!(&right_ty, Type::Bool) {
            let subject = self.maybe_string(|| {
                format!(
                    "{} vs {}",
                    self.format_type(&left_ty),
                    self.format_type(&right_ty)
                )
            });
            let result = self.maybe_string(|| "ok".to_string());
            Ok(self.make_trace("Check-Eq", None, subject, result, Vec::new))
        } else {
            let left_display = self.apply_for_display(&left.node.ty);
            let right_display = self.apply_for_display(&right.node.ty);
            Err(TypeError::new(
                TypeErrorKind::BinaryOperandMismatch {
                    op: *op,
                    left: left_display.clone(),
                    right: right_display.clone(),
                },
                left_span,
            )
            .with_primary_message(format!("has type `{}`", left_display.compact_display()))
            .with_secondary(
                right_span,
                format!("has type `{}`", right_display.compact_display()),
            ))
        }
    }

    /// Normalize a type for use in user-facing error messages.
    ///
    /// Like [`apply`], but also defaults unresolved int-constrained type
    /// variables to `i64` so that error messages show a concrete type name
    /// instead of an internal type variable like `t3`.
    fn apply_for_display(&self, ty: &Type) -> Type {
        ty.substitute_type(&self.subst, &self.int_vars).into_owned()
    }

    /// Fully normalize a type by applying the current substitution set.
    fn apply(&self, ty: &Type) -> Type {
        ty.substitute_type(&self.subst, &Default::default())
            .into_owned()
    }

    /// Rewrite every definition in the program with normalized types.
    fn apply_substitutions_program(&self, program: &mut TypedProgram) {
        for definition in &mut program.definitions {
            self.apply_definition(definition);
        }
    }

    fn apply_definition(&self, definition: &mut TypedDefinition) {
        match definition {
            TypedDefinition::Function(function) => self.apply_function(function),
            TypedDefinition::Utxo(utxo) => self.apply_utxo(utxo),
            TypedDefinition::Token(token) => self.apply_token(token),
            TypedDefinition::Test(test) => self.apply_block(&mut test.body),
            TypedDefinition::Import(_)
            | TypedDefinition::Struct(_)
            | TypedDefinition::Enum(_)
            | TypedDefinition::Abi(_)
            | TypedDefinition::Contract => {}
        }
    }

    fn apply_token(&self, token: &mut TypedTokenDef) {
        token.ty.substitute_in_place(&self.subst, &self.int_vars);
        for part in &mut token.parts {
            match part {
                TypedTokenPart::Storage(vars) => {
                    for var in vars {
                        var.ty.substitute_in_place(&self.subst, &self.int_vars);
                    }
                }
                TypedTokenPart::Function(func) => {
                    self.apply_function(func);
                }
                TypedTokenPart::AbiImpl {
                    abi,
                    span: _,
                    parts,
                } => {
                    abi.substitute_in_place(&self.subst, &self.int_vars);
                    for part in parts {
                        self.apply_function(part);
                    }
                }
            }
        }
    }

    fn apply_utxo(&self, utxo: &mut TypedUtxoDef) {
        utxo.ty.substitute_in_place(&self.subst, &self.int_vars);
        for part in &mut utxo.parts {
            match part {
                TypedUtxoPart::Storage(vars) => {
                    for var in vars {
                        var.ty.substitute_in_place(&self.subst, &self.int_vars);
                    }
                }
                TypedUtxoPart::Function(func) => {
                    self.apply_function(func);
                }
                TypedUtxoPart::AbiImpl {
                    abi,
                    span: _,
                    parts,
                } => {
                    abi.substitute_in_place(&self.subst, &self.int_vars);
                    for part in parts {
                        self.apply_function(part);
                    }
                }
            }
        }
    }

    fn apply_function(&self, function: &mut TypedFunctionDef) {
        function.ty.substitute_in_place(&self.subst, &self.int_vars);
        self.apply_block(&mut function.body);
    }

    /// Visit a single statement and normalize any embedded type annotations.
    fn apply_statement(&self, statement: &mut TypedStatement) {
        match statement {
            TypedStatement::VariableDeclaration {
                value, else_branch, ..
            } => {
                self.apply_expr(value);
                if let Some(block) = else_branch {
                    self.apply_block(block);
                }
            }
            TypedStatement::Assignment { value, .. } => {
                self.apply_expr(value);
            }
            TypedStatement::While { condition, body } => {
                self.apply_expr(condition);
                self.apply_block(body);
            }
            TypedStatement::Expression(expr) => self.apply_expr(expr),
            TypedStatement::Return(Some(expr)) => self.apply_expr(expr),
            TypedStatement::Return(None) => {}
            TypedStatement::Resume => {}
            TypedStatement::TryWith { subject, effects } => {
                self.apply_block(subject);
                for handler in effects {
                    self.apply_block(&mut handler.body);
                }
            }
        }
    }

    /// Visit each statement inside a block and normalize its annotations.
    fn apply_block(&self, block: &mut TypedBlock) {
        for statement in &mut block.statements {
            self.apply_statement(statement);
        }
        if let Some(expr) = &mut block.tail_expression {
            self.apply_expr(expr);
        }
    }

    /// Normalize the type attached to an expression and recursively visit its children.
    fn apply_expr(&self, expr: &mut Spanned<TypedExpr>) {
        expr.node
            .ty
            .substitute_in_place(&self.subst, &self.int_vars);
        match &mut expr.node.kind {
            TypedExprKind::Literal(_) | TypedExprKind::ScopedName { .. } => {}
            TypedExprKind::Unary { expr: inner, .. } => self.apply_expr(inner),
            TypedExprKind::Binary { left, right, .. } => {
                self.apply_expr(left);
                self.apply_expr(right);
            }
            TypedExprKind::Grouping(inner) => self.apply_expr(inner),
            TypedExprKind::Tuple(items) => {
                for item in items {
                    self.apply_expr(item);
                }
            }
            TypedExprKind::StructConstructor { fields, .. } => {
                for field in fields {
                    self.apply_expr(&mut field.value);
                }
            }
            TypedExprKind::FieldAccess { target, .. } => self.apply_expr(target),
            TypedExprKind::Block(block) => self.apply_block(block),
            TypedExprKind::If {
                branches,
                else_branch,
            } => {
                for (condition, then_branch) in branches {
                    match condition {
                        TypedIfCondition::Bool(expr) => self.apply_expr(expr),
                        TypedIfCondition::Is { original_type, .. } => {
                            original_type.substitute_in_place(&self.subst, &self.int_vars);
                        }
                    }
                    self.apply_block(then_branch);
                }
                if let Some(block) = else_branch {
                    self.apply_block(block);
                }
            }
            TypedExprKind::Match { scrutinee, arms } => {
                self.apply_expr(scrutinee);
                for arm in arms {
                    self.apply_block(&mut arm.body);
                }
            }
            TypedExprKind::Yield { abis: _ } => {}
            TypedExprKind::Call { callee, args } => {
                self.apply_expr(callee);

                for arg in args {
                    self.apply_expr(arg);
                }
            }
            TypedExprKind::Emit { callee, args } => {
                self.apply_expr(callee);
                for arg in args {
                    self.apply_expr(arg);
                }
            }
            TypedExprKind::Raise { callee, args } => {
                self.apply_expr(callee);
                for arg in args {
                    self.apply_expr(arg);
                }
            }
            TypedExprKind::Runtime { callee, args } => {
                self.apply_expr(callee);
                for arg in args {
                    self.apply_expr(arg);
                }
            }
            TypedExprKind::Error => {}
            TypedExprKind::Disclose { expr }
            | TypedExprKind::Upcast { expr }
            | TypedExprKind::Downcast { expr } => self.apply_expr(expr),
        }
    }

    /// Replace every quantified variable in `scheme` with a fresh type variable.
    fn instantiate(&mut self, scheme: &Scheme) -> Type {
        let mut mapping = HashMap::new();
        for var in &scheme.vars {
            mapping.insert(*var, self.fresh_var());
        }
        scheme
            .ty
            .substitute_type(&mapping, &Default::default())
            .into_owned()
    }

    /// Allocate a new inference variable unique to this inferencer.
    fn fresh_var_id(&mut self) -> TypeVarId {
        self.next_type_var.fresh()
    }

    fn fresh_var(&mut self) -> Type {
        Type::Var(self.fresh_var_id())
    }

    /// Create a fresh type variable constrained to integer types.
    /// Used for polymorphic integer literals.
    fn fresh_int_var(&mut self) -> Type {
        let id = self.fresh_var_id();
        self.int_vars.insert(id);
        Type::Var(id)
    }

    /// Default any unresolved integer type variables to `i64`.
    fn default_int_vars(&mut self) {
        for &id in &self.int_vars {
            let resolved = self.apply(&Type::Var(id));
            if matches!(resolved, Type::Var(_)) {
                self.subst.insert(id, Type::int());
            }
        }
        self.int_vars.clear();
    }

    /// Settle the integer types of the body just checked, then run the checks
    /// that had to wait for them: literals must fit their type, and negated
    /// values must be signed. Signatures are always annotated, so a body's
    /// integer types are final once the body is checked. The recorded literals
    /// and negations are consumed so they don't carry into the next body.
    fn settle_int_vars(&mut self) -> Result<(), TypeError> {
        self.default_int_vars();
        let mut errors = Vec::new();
        for (id, literal) in std::mem::take(&mut self.int_literal_values) {
            if let Type::Int(w) = self.apply(&Type::Var(id))
                // A negated literal in an unsigned type is reported below as
                // the negation, not as a range error.
                && !(literal.negated && !w.is_signed())
                // `value()` is `None` when the digits overflow `i128`, which no
                // supported integer type can hold either.
                && !literal.value().is_some_and(|value| w.fits(value))
            {
                let error = TypeError::new(
                    TypeErrorKind::LiteralOutOfRange {
                        literal: literal.to_string(),
                        ty: Type::Int(w),
                    },
                    literal.span,
                );
                errors.push((literal.span.start, error));
            }
        }
        for (id, span) in std::mem::take(&mut self.negated_int_vars) {
            if let Type::Int(w) = self.apply(&Type::Var(id))
                && !w.is_signed()
            {
                errors.push((span.start, Self::unsigned_negation_error(w, span)));
            }
        }
        // Report the first in source order, like other errors in a body.
        match errors.into_iter().min_by_key(|(start, _)| *start) {
            Some((_, error)) => Err(error),
            None => Ok(()),
        }
    }

    fn unsigned_negation_error(width: IntWidth, span: Span) -> TypeError {
        TypeError::new(
            TypeErrorKind::UnaryMismatch {
                op: UnaryOp::Negate,
                found: Type::Int(width),
            },
            span,
        )
        .with_primary_message(format!(
            "cannot negate unsigned type `{}`",
            width.display_name()
        ))
    }

    /// Render the current environment snapshot into a deterministic string.
    /// Resolves int-constrained type vars so traces show concrete types.
    fn format_env(&self, env: &TypeEnv) -> String {
        let snapshot = env.snapshot();
        if snapshot.is_empty() {
            "{}".to_string()
        } else {
            let entries = snapshot
                .iter()
                .map(|(name, scheme)| {
                    let display_ty = self.apply_for_display(&scheme.ty);
                    format!("{name}: {}", display_ty.compact_display())
                })
                .collect::<Vec<_>>();
            format!("{{{}}}", entries.join(", "))
        }
    }

    /// Pretty-print a statement for inclusion in the inference trace.
    fn format_statement_src(&self, statement: &Statement) -> String {
        formatter::statement(statement)
            .map(|s| s.trim().to_string())
            .unwrap_or_else(|_| format!("{statement:?}"))
    }

    /// Pretty-print an expression for inclusion in the inference trace.
    fn format_expr_src(&self, expr: &Spanned<Expr>) -> String {
        formatter::expression(&expr.node)
            .map(|s| s.trim().to_string())
            .unwrap_or_else(|_| format!("{:?}", expr.node))
    }

    /// Compute a string lazily, only when capture_traces is enabled.
    fn maybe_string<F>(&self, f: F) -> Option<String>
    where
        F: FnOnce() -> String,
    {
        if self.capture_traces { Some(f()) } else { None }
    }

    /// Assemble an inference tree node when tracing is active; otherwise return the default node.
    fn make_trace<C>(
        &self,
        rule: &str,
        context: Option<String>,
        subject: Option<String>,
        result: Option<String>,
        children: C,
    ) -> InferenceTree
    where
        C: FnOnce() -> Vec<InferenceTree>,
    {
        if !self.capture_traces {
            return InferenceTree::default();
        }

        let context = context.unwrap_or_default();
        let subject = subject.unwrap_or_default();
        let result = result.unwrap_or_default();
        let mut tree = InferenceTree::new(rule, context, subject, result);
        let kids = children();
        if !kids.is_empty() {
            tree = tree.with_children(kids);
        }
        tree
    }

    /// Produce a span sized to the formatted expression, avoiding trailing whitespace.
    fn label_span_for_expr(&self, expr: &Spanned<Expr>) -> Span {
        let formatted = self.format_expr_src(expr);
        let max_len = expr.span.end.saturating_sub(expr.span.start);
        let new_end = expr.span.start + formatted.len().min(max_len);
        Span {
            start: expr.span.start,
            end: new_end,
            context: expr.span.context,
        }
    }

    /// Short helper to format a type compactly for traces and error messages.
    /// Resolves int-constrained type vars to their default (`i64`) so that
    /// traces and errors never expose internal variable names like `t3`.
    fn format_type(&self, ty: &Type) -> String {
        self.apply_for_display(ty).compact_display().to_string()
    }

    /// Format the difference between the stored substitution map and a prior snapshot.
    fn format_subst_diff(&self, before: &HashMap<TypeVarId, Type>) -> String {
        let mut entries = Vec::new();
        for (key, value) in &self.subst {
            if before.get(key) != Some(value) {
                entries.push(format!("{}/{}", self.format_type(value), key));
            }
        }
        entries.sort();
        format!("{{{}}}", entries.join(", "))
    }

    /// Unify match arm types with custom error labels.
    ///
    /// The `current_arm` is the arm being checked, and `first_arm` is the first arm
    /// that established the expected type. On error, the primary label is on the
    /// current arm, and the secondary label explains that the first arm set the expectation.
    fn unify_match_arms(
        &mut self,
        current_arm_ty: &Type,
        first_arm_ty: &Type,
        current_arm_span: Span,
        first_arm_span: Span,
    ) -> Result<(Type, InferenceTree), TypeError> {
        let current_ty = self.apply(current_arm_ty);
        let first_ty = self.apply(first_arm_ty);

        match self.unify_inner(&current_ty, &first_ty) {
            Ok((result_ty, children, rule)) => {
                let subject = self.maybe_string(|| {
                    format!(
                        "{} ~ {}",
                        self.format_type(&current_ty),
                        self.format_type(&first_ty)
                    )
                });
                let result_repr = self.maybe_string(|| self.format_type(&result_ty));
                let tree = self.make_trace(rule, None, subject, result_repr, || children);
                Ok((result_ty, tree))
            }
            Err(_) => {
                let current_repr = self.format_type(&current_ty);
                let first_repr = self.format_type(&first_ty);
                let err = TypeError::new(
                    TypeErrorKind::GeneralMismatch {
                        expected: first_ty,
                        found: current_ty,
                    },
                    current_arm_span,
                )
                .with_primary_message(format!("has type `{current_repr}`"))
                .with_secondary(
                    first_arm_span,
                    format!("expected `{first_repr}` due to this"),
                );
                Err(err)
            }
        }
    }

    /// Inner unification logic that returns the result without creating error labels.
    fn unify_inner(
        &mut self,
        left: &Type,
        right: &Type,
    ) -> Result<(Type, Vec<InferenceTree>, &'static str), ()> {
        match (left, right) {
            (Type::Unit, Type::Unit) => Ok((Type::Unit, Vec::new(), "Unify-Const")),
            (Type::Bool, Type::Bool) => Ok((Type::Bool, Vec::new(), "Unify-Const")),
            (Type::Int(w1), Type::Int(w2)) if w1 == w2 => {
                Ok((Type::Int(*w1), Vec::new(), "Unify-Const"))
            }
            (Type::Function(left), Type::Function(right))
                if Arc::as_ptr(left) == Arc::as_ptr(right) =>
            {
                Ok((Type::Function(left.clone()), vec![], "Unify-Const"))
            }
            (Type::Function(left), Type::Function(right))
                if left.params.len() == right.params.len() && left.kind == right.kind =>
            {
                let mut children = Vec::new();
                for (l, r) in left.params.iter().zip(right.params.iter()) {
                    let (_, child, _) = self.unify_inner(&l.ty, &r.ty)?;
                    children.extend(child);
                }
                let (_, ret_child, _) = self.unify_inner(&left.result, &right.result)?;
                children.extend(ret_child);
                Ok((
                    Type::from(FunctionType {
                        params: left.params.clone(),
                        result: left.result.clone(),
                        kind: left.kind,
                        name_span: left.name_span,
                        callee: if left.callee == right.callee {
                            left.callee.clone()
                        } else {
                            None
                        },
                    }),
                    children,
                    "Unify-Arrow",
                ))
            }
            (Type::Tuple(left), Type::Tuple(right)) if Arc::as_ptr(left) == Arc::as_ptr(right) => {
                Ok((Type::Tuple(left.clone()), vec![], "Unify-Const"))
            }
            (Type::Tuple(ls), Type::Tuple(rs)) if ls.len() == rs.len() => {
                let mut children = Vec::new();
                for (l, r) in ls.iter().zip(rs.iter()) {
                    let (_, child, _) = self.unify_inner(l, r)?;
                    children.extend(child);
                }
                Ok((Type::Tuple(ls.clone()), children, "Unify-Tuple"))
            }
            // Records unify structurally: names are aliases, but fields must
            // line up in declaration order, matching `unify` below.
            (Type::Record(left), Type::Record(right))
                if Arc::as_ptr(left) == Arc::as_ptr(right) =>
            {
                Ok((Type::Record(left.clone()), vec![], "Unify-Const"))
            }
            (Type::Record(ls), Type::Record(rs)) if ls.fields.len() == rs.fields.len() => {
                let mut children = Vec::new();
                for (lf, rf) in ls.fields.iter().zip(rs.fields.iter()) {
                    if lf.name.as_str() != rf.name.as_str() {
                        return Err(());
                    }
                    let (_, child, _) = self.unify_inner(&lf.ty, &rf.ty)?;
                    children.extend(child);
                }
                Ok((Type::Record(ls.clone()), children, "Unify-Record"))
            }
            // Enums likewise unify by shape, not name, with variants compared
            // in declaration order.
            (Type::Enum(left), Type::Enum(right)) if Arc::as_ptr(left) == Arc::as_ptr(right) => {
                Ok((Type::Enum(left.clone()), vec![], "Unify-Const"))
            }
            (Type::Enum(ls), Type::Enum(rs)) if ls.variants.len() == rs.variants.len() => {
                let mut children = Vec::new();
                for (lv, rv) in ls.variants.iter().zip(rs.variants.iter()) {
                    if lv.name != rv.name {
                        return Err(());
                    }
                    match (&lv.kind, &rv.kind) {
                        (EnumVariantKind::Unit, EnumVariantKind::Unit) => {}
                        (EnumVariantKind::Tuple(lt), EnumVariantKind::Tuple(rt))
                            if lt.len() == rt.len() =>
                        {
                            for (l, r) in lt.iter().zip(rt.iter()) {
                                let (_, c, _) = self.unify_inner(l, r)?;
                                children.extend(c);
                            }
                        }
                        (EnumVariantKind::Struct(lf), EnumVariantKind::Struct(rf))
                            if lf.len() == rf.len() =>
                        {
                            for (l, r) in lf.iter().zip(rf.iter()) {
                                if l.name.as_str() != r.name.as_str() {
                                    return Err(());
                                }
                                let (_, c, _) = self.unify_inner(&l.ty, &r.ty)?;
                                children.extend(c);
                            }
                        }
                        _ => return Err(()),
                    }
                }
                Ok((Type::Enum(ls.clone()), children, "Unify-Enum"))
            }
            // Utxo and Token types are nominal and only unify with themselves.
            (Type::UtxoAny, Type::UtxoAny) => Ok((Type::UtxoAny, Vec::new(), "Unify-Const")),
            (Type::Utxo(left), Type::Utxo(right)) if Arc::as_ptr(left) == Arc::as_ptr(right) => {
                Ok((Type::Utxo(left.clone()), Vec::new(), "Unify-Const"))
            }
            (Type::TokenAny, Type::TokenAny) => Ok((Type::TokenAny, Vec::new(), "Unify-Const")),
            (Type::Token(left), Type::Token(right)) if Arc::as_ptr(left) == Arc::as_ptr(right) => {
                Ok((Type::Token(left.clone()), Vec::new(), "Unify-Const"))
            }
            // TODO: structural unification for Abi types
            (Type::Abi(left), Type::Abi(right)) if Arc::as_ptr(left) == Arc::as_ptr(right) => {
                Ok((Type::Abi(left.clone()), Vec::new(), "Unify-Const"))
            }
            (Type::Var(id1), Type::Var(id2)) if id1 == id2 => {
                Ok((Type::Var(*id1), Vec::new(), "Unify-Var"))
            }
            (Type::Var(id), ty) => {
                if ty.contains_var(*id, &self.subst) {
                    return Err(());
                }
                // If this var is int-constrained, verify the target is an int type
                // or propagate the constraint to another var.
                if self.int_vars.contains(id) {
                    match &ty {
                        Type::Int(_) => {} // OK
                        Type::Var(other_id) => {
                            // Propagate int constraint to the other var
                            self.int_vars.insert(*other_id);
                            // Also propagate literal value tracking if present
                            if let Some(val) = self.int_literal_values.get(id).cloned() {
                                self.int_literal_values.entry(*other_id).or_insert(val);
                            }
                        }
                        _ => return Err(()),
                    }
                }
                self.subst.insert(*id, ty.clone());
                Ok((ty.clone(), Vec::new(), "Unify-Var"))
            }
            (ty, Type::Var(id)) => {
                if ty.contains_var(*id, &self.subst) {
                    return Err(());
                }
                // If this var is int-constrained, verify the target is an int type
                // or propagate the constraint to another var.
                if self.int_vars.contains(id) {
                    match &ty {
                        Type::Int(_) => {} // OK
                        Type::Var(other_id) => {
                            self.int_vars.insert(*other_id);
                            if let Some(val) = self.int_literal_values.get(id).cloned() {
                                self.int_literal_values.entry(*other_id).or_insert(val);
                            }
                        }
                        _ => return Err(()),
                    }
                }
                self.subst.insert(*id, ty.clone());
                Ok((ty.clone(), Vec::new(), "Unify-Var"))
            }
            _ => Err(()),
        }
    }

    /// Unify two types, updating the substitution set and returning a trace node.
    fn unify(
        &mut self,
        left: &Type,
        right: &Type,
        left_span: Span,
        right_span: Span,
        error_kind: TypeErrorKind,
    ) -> Result<(Type, InferenceTree), TypeError> {
        let left = self.apply(left);
        let right = self.apply(right);
        let subject = self
            .maybe_string(|| format!("{} ~ {}", self.format_type(&left), self.format_type(&right)));
        let before = if self.capture_traces {
            Some(self.subst.clone())
        } else {
            None
        };

        let (result_ty, children, rule) = match (left, right) {
            (Type::Unit, Type::Unit) => (Type::Unit, Vec::new(), "Unify-Const"),
            (Type::Bool, Type::Bool) => (Type::Bool, Vec::new(), "Unify-Const"),
            (Type::Int(w1), Type::Int(w2)) if w1 == w2 => {
                (Type::Int(w1), Vec::new(), "Unify-Const")
            }
            (Type::Function(left), Type::Function(right))
                if Arc::as_ptr(&left) == Arc::as_ptr(&right) =>
            {
                (Type::Function(left), Vec::new(), "Unify-Const")
            }
            (Type::Function(left), Type::Function(right)) => {
                if left.params.len() != right.params.len() {
                    return Err(TypeError::new(error_kind, left_span)
                        .with_secondary(right_span, "function arity mismatch"));
                }
                if left.kind != right.kind {
                    return Err(TypeError::new(error_kind, left_span)
                        .with_secondary(right_span, "function kind mismatch"));
                }

                let mut arrow_children = Vec::new();
                for (l, r) in left.params.iter().zip(right.params.iter()) {
                    let (_, child) = self.unify(
                        &l.ty,
                        &r.ty,
                        left_span,
                        right_span,
                        TypeErrorKind::GeneralMismatch {
                            expected: l.ty.clone(),
                            found: r.ty.clone(),
                        },
                    )?;
                    arrow_children.push(child);
                }

                let (_, ret_child) = self.unify(
                    &left.result,
                    &right.result,
                    left_span,
                    right_span,
                    TypeErrorKind::GeneralMismatch {
                        expected: left.result.clone(),
                        found: right.result.clone(),
                    },
                )?;
                arrow_children.push(ret_child);

                (
                    Type::from(FunctionType {
                        params: left.params.clone(),
                        result: left.result.clone(),
                        kind: left.kind,
                        name_span: left.name_span,
                        callee: if left.callee == right.callee {
                            left.callee.clone()
                        } else {
                            None
                        },
                    }),
                    arrow_children,
                    "Unify-Arrow",
                )
            }
            (Type::Tuple(left), Type::Tuple(right))
                if Arc::as_ptr(&left) == Arc::as_ptr(&right) =>
            {
                (Type::Tuple(left), Vec::new(), "Unify-Const")
            }
            (Type::Tuple(ls), Type::Tuple(rs)) => {
                if ls.len() != rs.len() {
                    return Err(TypeError::new(error_kind, left_span)
                        .with_secondary(right_span, "type mismatch"));
                }

                let mut tuple_children = Vec::new();
                for (l, r) in ls.iter().zip(rs.iter()) {
                    let (_, child) = self.unify(
                        l,
                        r,
                        left_span,
                        right_span,
                        TypeErrorKind::GeneralMismatch {
                            expected: l.clone(),
                            found: r.clone(),
                        },
                    )?;
                    tuple_children.push(child);
                }
                (Type::Tuple(ls), tuple_children, "Unify-Tuple")
            }
            (Type::Record(left), Type::Record(right))
                if Arc::as_ptr(&left) == Arc::as_ptr(&right) =>
            {
                (Type::Record(left), Vec::new(), "Unify-Const")
            }
            (Type::Record(ls), Type::Record(rs)) => {
                if ls.fields.len() != rs.fields.len()
                    || ls
                        .fields
                        .iter()
                        .zip(rs.fields.iter())
                        .any(|(l, r)| l.name.as_str() != r.name.as_str())
                {
                    return Err(TypeError::new(error_kind, left_span)
                        .with_secondary(right_span, "struct field mismatch"));
                }

                let mut record_children = Vec::new();
                for (left_field, right_field) in ls.fields.iter().zip(rs.fields.iter()) {
                    let (_, trace) = self.unify(
                        &left_field.ty,
                        &right_field.ty,
                        left_span,
                        right_span,
                        TypeErrorKind::GeneralMismatch {
                            expected: left_field.ty.clone(),
                            found: right_field.ty.clone(),
                        },
                    )?;
                    record_children.push(trace);
                }
                (Type::Record(ls), record_children, "Unify-Record")
            }
            (Type::Enum(left), Type::Enum(right)) if Arc::as_ptr(&left) == Arc::as_ptr(&right) => {
                (Type::Enum(left), Vec::new(), "Unify-Const")
            }
            (Type::Enum(ls), Type::Enum(rs)) => {
                if ls.variants.len() != rs.variants.len()
                    || ls
                        .variants
                        .iter()
                        .zip(rs.variants.iter())
                        .any(|(l, r)| l.name != r.name)
                {
                    return Err(TypeError::new(error_kind, left_span)
                        .with_secondary(right_span, "enum variant mismatch"));
                }

                let mut enum_children = Vec::new();
                for (left_variant, right_variant) in ls.variants.iter().zip(rs.variants.iter()) {
                    match (&left_variant.kind, &right_variant.kind) {
                        (EnumVariantKind::Unit, EnumVariantKind::Unit) => {}
                        (
                            EnumVariantKind::Tuple(left_payload),
                            EnumVariantKind::Tuple(right_payload),
                        ) => {
                            if left_payload.len() != right_payload.len() {
                                return Err(TypeError::new(error_kind, left_span)
                                    .with_secondary(right_span, "enum payload mismatch"));
                            }
                            for (left_ty, right_ty) in left_payload.iter().zip(right_payload.iter())
                            {
                                let (_, trace) = self.unify(
                                    left_ty,
                                    right_ty,
                                    left_span,
                                    right_span,
                                    TypeErrorKind::GeneralMismatch {
                                        expected: left_ty.clone(),
                                        found: right_ty.clone(),
                                    },
                                )?;
                                enum_children.push(trace);
                            }
                        }
                        (
                            EnumVariantKind::Struct(left_fields),
                            EnumVariantKind::Struct(right_fields),
                        ) => {
                            if left_fields.len() != right_fields.len()
                                || left_fields
                                    .iter()
                                    .zip(right_fields.iter())
                                    .any(|(l, r)| l.name.as_str() != r.name.as_str())
                            {
                                return Err(TypeError::new(error_kind, left_span)
                                    .with_secondary(right_span, "enum payload mismatch"));
                            }

                            for (left_field, right_field) in
                                left_fields.iter().zip(right_fields.iter())
                            {
                                let (_, trace) = self.unify(
                                    &left_field.ty,
                                    &right_field.ty,
                                    left_span,
                                    right_span,
                                    TypeErrorKind::GeneralMismatch {
                                        expected: left_field.ty.clone(),
                                        found: right_field.ty.clone(),
                                    },
                                )?;
                                enum_children.push(trace);
                            }
                        }
                        _ => {
                            return Err(TypeError::new(error_kind, left_span)
                                .with_secondary(right_span, "enum payload mismatch"));
                        }
                    }
                }
                (Type::Enum(ls), enum_children, "Unify-Enum")
            }
            (Type::UtxoAny, Type::UtxoAny) => (Type::UtxoAny, Vec::new(), "Unify-Const"),
            (Type::Utxo(left), Type::Utxo(right)) if Arc::as_ptr(&left) == Arc::as_ptr(&right) => {
                (Type::Utxo(left), Vec::new(), "Unify-Const")
            }
            (Type::TokenAny, Type::TokenAny) => (Type::TokenAny, Vec::new(), "Unify-Const"),
            (Type::Token(left), Type::Token(right))
                if Arc::as_ptr(&left) == Arc::as_ptr(&right) =>
            {
                (Type::Token(left), Vec::new(), "Unify-Const")
            }
            (Type::Abi(left), Type::Abi(right)) if Arc::as_ptr(&left) == Arc::as_ptr(&right) => {
                (Type::Abi(left), Vec::new(), "Unify-Const")
            }
            (Type::Var(id), ty) => {
                self.bind(id, &ty, left_span, right_span, error_kind)?;
                (ty, Vec::new(), "Unify-Var")
            }
            (ty, Type::Var(id)) => {
                self.bind(id, &ty, right_span, left_span, error_kind)?;
                (ty, Vec::new(), "Unify-Var")
            }
            (left, right) => {
                let mut err = TypeError::new(error_kind, left_span);
                if left_span != right_span {
                    let left_repr = self.format_type(&left);
                    let right_repr = self.format_type(&right);
                    err = err
                        .with_primary_message(format!("has type `{left_repr}`"))
                        .with_secondary(right_span, format!("has type `{right_repr}`"));
                }
                return Err(err);
            }
        };

        let result_repr = if let Some(before) = before.as_ref() {
            self.maybe_string(|| self.format_subst_diff(before))
        } else {
            None
        };
        let tree = self.make_trace(rule, None, subject, result_repr, || children);
        Ok((result_ty, tree))
    }

    /// Returns `true` if `ty` is either a concrete `Type::Int(_)` or an int-constrained type variable.
    fn is_int_like(&self, ty: &Type) -> bool {
        match ty {
            Type::Int(_) => true,
            Type::Var(id) => self.int_vars.contains(id),
            _ => false,
        }
    }

    fn bind(
        &mut self,
        var: TypeVarId,
        ty: &Type,
        var_span: Span,
        other_span: Span,
        kind: TypeErrorKind,
    ) -> Result<(), TypeError> {
        if *ty == Type::Var(var) {
            return Ok(());
        }

        if ty.contains_var(var, &self.subst) {
            return Err(TypeError::new(kind, var_span)
                .with_secondary(other_span, "would create an infinite type"));
        }

        // If this var is int-constrained, verify the target is an int type
        // or propagate the constraint to another var.
        if self.int_vars.contains(&var) {
            match ty {
                Type::Int(_) => {} // OK — concrete int type
                Type::Var(other_id) => {
                    // Propagate int constraint to the other var
                    self.int_vars.insert(*other_id);
                    // Also propagate literal value tracking if present
                    if let Some(val) = self.int_literal_values.get(&var).cloned() {
                        self.int_literal_values.entry(*other_id).or_insert(val);
                    }
                }
                _ => {
                    // Label both sides like a general mismatch, then point at
                    // the literal that made this an integer.
                    let mut err = TypeError::new(kind, var_span);
                    if var_span != other_span {
                        err = err
                            .with_primary_message("has an integer type")
                            .with_secondary(
                                other_span,
                                format!("has type `{}`", self.format_type(ty)),
                            );
                    }
                    if let Some(literal) = self.int_literal_values.get(&var)
                        && ![var_span, other_span].contains(&literal.span)
                    {
                        err = err.with_secondary(literal.span, "integer literal");
                    }
                    return Err(err);
                }
            }
        }

        self.subst.insert(var, ty.clone());
        Ok(())
    }
}
