//! State tracking for an open text document.

use std::collections::{HashMap, HashSet};
use std::fmt;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use ropey::Rope;
use starstream_compiler::typecheck::TypedModuleContents;
use starstream_types::FunctionKind;
use tower_lsp_server::lsp_types::{
    DiagnosticSeverity, DocumentSymbol, DocumentSymbolResponse, Hover, HoverContents, Location,
    MarkupContent, MarkupKind, Position, Range, SymbolKind, TextEdit, Uri,
};

use starstream_compiler::{
    formatter, parse_program,
    parser::ParseError,
    typecheck::typecheck_program,
    typecheck::{TypeError, TypeWarning, TypecheckOptions, TypecheckSuccess},
};
use starstream_types::{
    CommentMap, DUMMY_SPAN, FileSystem, FunctionDef, GenericTypeDef, OverlayFs, Span, Spanned,
    TypeVarId, TypedTokenDef, TypedTokenPart, TypedUtxoDef, TypedUtxoPart, Vfs,
    ast::{self as untyped_ast, Program, TypeAnnotation},
    typed_ast::{
        TypedAbiDef, TypedBlock, TypedDefinition, TypedEnumDef, TypedExpr, TypedExprKind,
        TypedFunctionDef, TypedIfCondition, TypedImportDef, TypedMatchArm, TypedPattern,
        TypedProgram, TypedStatement, TypedStructDef, TypedStructFieldInitializer,
    },
    types::{EnumType, EnumVariantKind, Type},
};

use crate::diagnostics::diagnostic_to_lsp;

/// Analysis data cached for an open document.
#[derive(Debug)]
pub struct DocumentState {
    /// Rope representation of the document text for efficient position/offset conversions.
    rope: Rope,
    /// LSP document version, used to track incremental updates.
    version: Option<i32>,
    /// Untyped AST produced by the parser, if parsing succeeded.
    program: Option<Arc<Program>>,
    /// Typed AST and inference results, if type-checking succeeded.
    typed: Option<TypecheckSuccess>,
    /// Parse and type diagnostics converted to LSP diagnostics.
    diagnostics: Vec<tower_lsp_server::lsp_types::Diagnostic>,
    /// Hover information indexed by source span.
    hover_entries: Vec<HoverEntry>,
    /// Go-to-definition mappings from usage spans to definition spans.
    definition_entries: Vec<DefinitionEntry>,
    /// Hierarchical document symbols for the outline view.
    document_symbols: Vec<DocumentSymbol>,
    /// Maps type names (structs, enums) to their definition spans.
    type_definitions: HashMap<String, Span>,
    /// Maps function names to their definition spans.
    function_definitions: HashMap<String, Span>,
    /// Maps struct name -> field name -> field definition span.
    struct_field_definitions: HashMap<String, HashMap<String, Span>>,
    /// Maps struct name -> field name -> field type.
    struct_field_types: HashMap<String, HashMap<String, Type>>,
    /// Maps enum name -> variant name -> variant definition span.
    enum_variant_definitions: HashMap<String, HashMap<String, Span>>,
    /// Maps (enum, variant) -> field name -> field definition span for struct variants.
    enum_variant_field_definitions: HashMap<EnumVariantKey, HashMap<String, Span>>,
    /// Maps (enum, variant) -> payload info (tuple types or struct field types).
    enum_variant_infos: HashMap<EnumVariantKey, EnumVariantPayloadInfo>,
    /// List of struct types for quick lookup by name.
    struct_type_index: Vec<StructTypeEntry>,
    /// Maps struct name -> its resolved Type.
    struct_types: HashMap<String, Type>,
    /// Maps enum name -> its resolved Type.
    enum_types: HashMap<String, Type>,
    /// Maps imported local names to their definition spans (in import statement).
    import_definitions: HashMap<String, Span>,
    /// Maps function name -> (signature, doc comment) for call-site hover.
    function_docs: HashMap<String, (String, String)>,
    /// Maps struct name -> doc comment for type annotation hover.
    struct_docs: HashMap<String, String>,
    /// Maps enum name -> doc comment for type annotation hover.
    enum_docs: HashMap<String, String>,
    /// Maps struct name -> field name -> doc comment for field access hover.
    struct_field_docs: HashMap<String, HashMap<String, String>>,
    /// Maps ABI name -> method name -> (signature label, doc comment) for method call hover.
    abi_method_info: HashMap<String, HashMap<String, (String, Option<String>)>>,
    /// Maps (enum, variant) -> doc comment for variant usage hover.
    enum_variant_docs: HashMap<EnumVariantKey, String>,
    /// Generic type definitions from the type checker (Option, Result, etc.).
    generic_types: HashMap<String, GenericTypeDef>,
    /// Comment map for efficient span-based comment lookups.
    comment_map: CommentMap,
    /// Canonical paths of every module this document's analysis depends on
    /// (itself plus its transitive imports). Used to decide which open
    /// documents need re-checking when another file changes.
    dependencies: HashSet<PathBuf>,
    /// Import item spans (in this document) -> the imported definition's
    /// location in another file.
    import_targets: HashMap<(usize, usize), Location>,
}

#[allow(unused)]
impl DocumentState {
    /// Create initial document state from raw text. `workspace_folders` is
    /// the list of roots the editor announced during `initialize`; the
    /// document picks the first one that contains it as its scan root.
    pub fn from_text(
        uri: &Uri,
        text: &str,
        version: Option<i32>,
        workspace_folders: &[PathBuf],
        vfs: &OverlayFs,
    ) -> Self {
        let mut state = Self {
            rope: Rope::from_str(text),
            version,
            program: None,
            typed: None,
            diagnostics: Vec::new(),
            hover_entries: Vec::new(),
            definition_entries: Vec::new(),
            document_symbols: Vec::new(),
            type_definitions: HashMap::new(),
            function_definitions: HashMap::new(),
            struct_field_definitions: HashMap::new(),
            struct_field_types: HashMap::new(),
            enum_variant_definitions: HashMap::new(),
            enum_variant_field_definitions: HashMap::new(),
            enum_variant_infos: HashMap::new(),
            struct_type_index: Vec::new(),
            struct_types: HashMap::new(),
            enum_types: HashMap::new(),
            import_definitions: HashMap::new(),
            function_docs: HashMap::new(),
            struct_docs: HashMap::new(),
            enum_docs: HashMap::new(),
            struct_field_docs: HashMap::new(),
            abi_method_info: HashMap::new(),
            enum_variant_docs: HashMap::new(),
            generic_types: HashMap::new(),
            comment_map: CommentMap::new(),
            dependencies: HashSet::new(),
            import_targets: HashMap::new(),
        };

        state.reanalyse(uri, text, workspace_folders, vfs);

        state
    }

    /// Update the stored text + version and recompute analysis artifacts.
    pub fn update(
        &mut self,
        uri: &Uri,
        text: &str,
        version: Option<i32>,
        workspace_folders: &[PathBuf],
        vfs: &OverlayFs,
    ) {
        self.rope = Rope::from_str(text);

        self.version = version;

        self.reanalyse(uri, text, workspace_folders, vfs);
    }

    /// Whether this document's last analysis read the module at `path`.
    pub fn depends_on(&self, path: &Path) -> bool {
        self.dependencies.contains(path)
    }

    /// Most recent diagnostics derived from parsing and typechecking.
    pub fn diagnostics(&self) -> &[tower_lsp_server::lsp_types::Diagnostic] {
        &self.diagnostics
    }

    /// Document version reflected in the currently cached state.
    pub fn version(&self) -> Option<i32> {
        self.version
    }

    /// Typed AST produced by the typechecker, if type-checking succeeded.
    #[allow(dead_code)]
    pub fn typed(&self) -> Option<&TypecheckSuccess> {
        self.typed.as_ref()
    }

    /// Untyped AST produced by the parser, if parsing succeeded.
    pub fn program(&self) -> Option<&Program> {
        self.program.as_deref()
    }

    /// Rope representation covering the latest snapshot of the document.
    #[allow(dead_code)]
    pub fn rope(&self) -> &Rope {
        &self.rope
    }

    /// Cached document symbols if type-checking succeeded.
    pub fn document_symbols(&self) -> Option<DocumentSymbolResponse> {
        let _ = self.typed.as_ref()?;

        Some(DocumentSymbolResponse::Nested(
            self.document_symbols.clone(),
        ))
    }

    fn reanalyse(&mut self, uri: &Uri, text: &str, workspace_folders: &[PathBuf], vfs: &OverlayFs) {
        self.diagnostics.clear();
        self.dependencies.clear();
        self.import_targets.clear();
        self.program = None;
        self.typed = None;
        self.hover_entries.clear();
        self.definition_entries.clear();
        self.document_symbols.clear();
        self.type_definitions.clear();
        self.function_definitions.clear();
        self.struct_field_definitions.clear();
        self.struct_field_types.clear();
        self.enum_variant_definitions.clear();
        self.enum_variant_field_definitions.clear();
        self.enum_variant_infos.clear();
        self.struct_type_index.clear();
        self.struct_types.clear();
        self.enum_types.clear();
        self.import_definitions.clear();
        self.function_docs.clear();
        self.struct_docs.clear();
        self.enum_docs.clear();
        self.struct_field_docs.clear();
        self.abi_method_info.clear();
        self.enum_variant_docs.clear();
        self.generic_types.clear();

        let parse_output = parse_program(text);

        // Get the CommentMap before consuming parse_output
        self.comment_map = parse_output.comment_map();

        for error in parse_output.errors() {
            self.push_parse_error(uri, error);
        }

        let program = parse_output.program().cloned().map(Arc::new);

        self.program = program;

        if self.program.is_some() {
            // For URIs that point at a real file on disk, always go through
            // the multi-file graph driver — never fall through to single-file
            // mode. That avoids surfacing the W0002 ("path import ignored
            // in single-file mode") warning anywhere except the browser
            // playground, where there's no filesystem to scan.
            if !self.try_typecheck_via_workspace(uri, text, workspace_folders, vfs) {
                let program = self.program.clone().unwrap();
                match typecheck_program(program.as_ref(), TypecheckOptions::default()) {
                    Ok(typed) => {
                        for warning in &typed.warnings {
                            self.push_type_warning(uri, warning.clone());
                        }

                        self.generic_types = typed.generic_types.clone();

                        let program_ast = self.program.clone();
                        self.build_indexes(&typed.program, program_ast.as_deref(), text);

                        self.typed = Some(typed);
                    }
                    Err(failure) => {
                        for warning in failure.warnings {
                            self.push_type_warning(uri, warning);
                        }
                        for error in failure.errors {
                            self.push_type_error(uri, error);
                        }
                    }
                }
            }
        }
    }

    /// Type-check this document using the multi-file graph driver.
    ///
    /// Strategy:
    ///   1. Pick a scan root: the first `workspace_folders` entry that
    ///      contains the open file. If the editor didn't announce any
    ///      folders (or none of them contain this file), fall back to the
    ///      file's parent directory.
    ///   2. Build one workspace module graph rooted at that directory. If
    ///      the open file is a node in that graph, drive type-checking
    ///      through the graph and surface diagnostics for the open file.
    ///   3. Otherwise (file is outside the scan root, or the workspace scan
    ///      itself errored), fall back to a single-file graph rooted at
    ///      the open file. Still goes through `typecheck_modules`, so
    ///      W0002 doesn't fire.
    ///
    /// Every read goes through `vfs`, so open editor buffers (which the
    /// server layers over the real filesystem) shadow what's on disk.
    ///
    /// Returns `false` when the URI isn't a filesystem path (`untitled:`,
    /// etc.), the file can't be found through `vfs`, or no graph could be
    /// built and none of the errors belong to this file. The caller then
    /// falls back to `typecheck_program`, where W0002 *will* fire on path
    /// imports.
    fn try_typecheck_via_workspace(
        &mut self,
        uri: &Uri,
        text: &str,
        workspace_folders: &[PathBuf],
        vfs: &OverlayFs,
    ) -> bool {
        let Some(file_path) = uri_to_file_path(uri) else {
            return false;
        };
        let Ok(canonical_file) = vfs.canonicalize(&file_path) else {
            return false;
        };
        self.dependencies.insert(canonical_file.clone());

        let workspace_root = workspace_root_for(vfs, &canonical_file, workspace_folders);

        // One workspace graph for the whole project; contracts are codegen
        // entries inside it. The open file is just a node — it might be a
        // contract, an imported helper, or a loose orphan. Either way the
        // graph knows about it.
        let mut fs = FileSystem::with_vfs(vfs.clone());
        if let Ok(graph) =
            starstream_compiler::ModuleGraph::from_workspace(&mut fs, &workspace_root)
            && let Some(module_id) = graph.find_by_path(&canonical_file)
        {
            self.run_graph_typecheck(uri, text, &graph, module_id);
            return true;
        }

        // Either the workspace scan blew up (e.g. a broken file or
        // cross-contract import somewhere we don't own), or the open file
        // isn't reachable from it (an ad-hoc file outside the scanned tree).
        // Still give *this* file diagnostics by rooting a graph at it.
        let mut local_fs = FileSystem::with_vfs(vfs.clone());
        match starstream_compiler::ModuleGraph::from_entry(&mut local_fs, &canonical_file) {
            Ok((local_graph, module_id)) => {
                self.run_graph_typecheck(uri, text, &local_graph, module_id);
            }
            Err(errors) => {
                // Track what was read so fixing an imported file re-checks
                // this one.
                self.dependencies.extend(
                    local_fs
                        .dependencies
                        .iter()
                        .filter_map(|p| vfs.canonicalize(p).ok()),
                );
                // Without a graph we can't type-check against the imports.
                // If none of the problems are attributable to this file
                // (e.g. a cycle further down), check it on its own rather
                // than showing nothing.
                if !self.report_graph_errors(vfs, &canonical_file, &errors) {
                    return false;
                }
            }
        }
        true
    }

    /// Report module-graph errors that belong to this document: problems
    /// with its own imports, and direct imports of files that don't parse.
    /// Errors inside other files show up when those files are open. Returns
    /// whether anything was reported.
    fn report_graph_errors(
        &mut self,
        vfs: &OverlayFs,
        file: &Path,
        errors: &[starstream_compiler::ModuleGraphError],
    ) -> bool {
        let before = self.diagnostics.len();
        let mut direct_imports = None;
        for error in errors {
            if let Some((importer, span)) = error.import_site() {
                if importer == starstream_compiler::ModuleId::ENTRY {
                    self.push_import_error(span, &error.to_string());
                }
            } else if let starstream_compiler::ModuleGraphError::Parse { source, .. } = error {
                let broken = Path::new(source.name());
                if broken == file {
                    // Already reported by our own parse.
                    continue;
                }
                let imports =
                    direct_imports.get_or_insert_with(|| self.direct_path_imports(vfs, file));
                for (path, raw, span) in imports.iter() {
                    if path == broken {
                        let message = format!("imported module `{raw}` has errors");
                        self.push_import_error(*span, &message);
                    }
                }
            }
        }
        self.diagnostics.dedup();
        self.diagnostics.len() > before
    }

    /// This document's path imports as (canonical target, raw path, span).
    fn direct_path_imports(&self, vfs: &OverlayFs, file: &Path) -> Vec<(PathBuf, String, Span)> {
        let Some(program) = self.program.as_deref() else {
            return Vec::new();
        };
        let dir = file.parent().unwrap_or(Path::new("/"));
        program
            .definitions
            .iter()
            .filter_map(|def| match &def.node {
                untyped_ast::Definition::Import(untyped_ast::ImportDef {
                    from: untyped_ast::ImportSource::Path(path),
                    ..
                }) => {
                    let target = vfs.canonicalize(&dir.join(&path.value)).ok()?;
                    Some((target, path.value.clone(), path.span))
                }
                _ => None,
            })
            .collect()
    }

    fn push_import_error(&mut self, span: Span, message: &str) {
        self.diagnostics
            .push(tower_lsp_server::lsp_types::Diagnostic {
                range: self.span_to_range(span),
                severity: Some(DiagnosticSeverity::ERROR),
                source: Some("starstream".into()),
                message: message.into(),
                ..Default::default()
            });
    }

    fn run_graph_typecheck(
        &mut self,
        uri: &Uri,
        text: &str,
        graph: &starstream_compiler::ModuleGraph,
        module_id: starstream_compiler::ModuleId,
    ) {
        let reachable = graph.reachable_from(module_id);
        self.dependencies.extend(
            reachable
                .iter()
                .map(|id| graph.module(*id).abs_path.clone()),
        );
        self.collect_import_targets(graph, module_id);

        match starstream_compiler::typecheck_modules(graph, TypecheckOptions::default()) {
            Ok(success) => {
                for (id, warning) in &success.warnings {
                    if *id == module_id {
                        self.push_type_warning(uri, warning.clone());
                    }
                }
                self.apply_typed_module(text, &success, module_id);
            }
            Err(failure) => {
                for (id, warning) in failure.warnings {
                    if id == module_id {
                        self.push_type_warning(uri, warning);
                    }
                }
                for (id, error) in failure.errors {
                    if id == module_id {
                        self.push_type_error(uri, error);
                    }
                }
            }
        }
    }

    /// Record where each path-imported item is defined, for cross-file
    /// go-to-definition.
    fn collect_import_targets(
        &mut self,
        graph: &starstream_compiler::ModuleGraph,
        module_id: starstream_compiler::ModuleId,
    ) {
        let starstream_compiler::module_graph::ModuleContents::Starstream(program) =
            &graph.module(module_id).contents
        else {
            return;
        };
        for edge in graph.edges_of(module_id) {
            let Some(untyped_ast::Definition::Import(import)) =
                program.definitions.get(edge.def_index).map(|d| &d.node)
            else {
                continue;
            };
            let untyped_ast::ImportItems::Named(items) = &import.items else {
                continue;
            };
            let target = graph.module(edge.target);
            let Some(target_uri) = file_path_to_uri(&target.abs_path) else {
                continue;
            };
            let target_rope = Rope::from_str(&target.source);
            for item in items {
                let Some(local) = item.local.opt_span() else {
                    continue;
                };
                let range = match &target.contents {
                    starstream_compiler::module_graph::ModuleContents::Starstream(
                        target_program,
                    ) => {
                        let Some(span) =
                            top_level_definition_span(target_program, &item.imported.name)
                        else {
                            continue;
                        };
                        Range {
                            start: offset_to_position_in(&target_rope, span.start),
                            end: offset_to_position_in(&target_rope, span.end),
                        }
                    }
                    // No meaningful position inside a binary module.
                    _ => Range::default(),
                };
                self.import_targets.insert(
                    (local.start, local.end),
                    Location {
                        uri: target_uri.clone(),
                        range,
                    },
                );
            }
        }
    }

    fn apply_typed_module(
        &mut self,
        text: &str,
        success: &starstream_compiler::TypedModuleGraph,
        module_id: starstream_compiler::ModuleId,
    ) {
        self.generic_types = success.generic_types.clone();

        let entry_typed = success
            .modules
            .iter()
            .find(|m| m.id == module_id)
            .expect("module id we just observed must be present");
        let TypedModuleContents::Starstream(entry_program) = &entry_typed.contents else {
            return;
        };

        let program_ast = self.program.clone();
        self.build_indexes(entry_program, program_ast.as_deref(), text);

        self.typed = Some(TypecheckSuccess {
            program: entry_program.clone(),
            traces: Vec::new(),
            generic_types: success.generic_types.clone(),
            warnings: Vec::new(),
        });
    }

    fn push_parse_error(&mut self, uri: &Uri, error: &ParseError) {
        let diag = diagnostic_to_lsp(&self.rope, uri, error);

        self.diagnostics.push(diag);
    }

    fn push_type_error(&mut self, uri: &Uri, error: TypeError) {
        let diag = diagnostic_to_lsp(&self.rope, uri, &error);

        self.diagnostics.push(diag);
    }

    fn push_type_warning(&mut self, uri: &Uri, warning: TypeWarning) {
        let diag = diagnostic_to_lsp(&self.rope, uri, &warning);

        self.diagnostics.push(diag);
    }

    /// Format the cached AST. Returns `None` if parsing failed.
    pub fn format(&self) -> Result<Option<String>, fmt::Error> {
        let program = match self.program() {
            Some(program) => program,
            None => return Ok(None),
        };

        let str = self.rope.to_string();
        formatter::program(program, &str, &self.comment_map).map(Some)
    }

    /// Resolve hover information for the given cursor position.
    pub fn hover(&self, position: Position) -> Option<Hover> {
        let offset = self.position_to_offset(position)?;

        let entry = self
            .hover_entries
            .iter()
            .filter(|entry| entry.contains(offset))
            .min_by_key(|entry| (entry.len(), entry.span.start))?;

        let range = self.span_to_range(entry.span);

        let value = match &entry.doc {
            Some(doc) => format!("```star\n{}\n```\n---\n{}", entry.label, doc),
            None => format!("```star\n{}\n```", entry.label),
        };

        let contents = HoverContents::Markup(MarkupContent {
            kind: MarkupKind::Markdown,
            value,
        });

        Some(Hover {
            contents,
            range: Some(range),
        })
    }

    /// Resolve go-to-definition for the given position.
    pub fn goto_definition(&self, uri: &Uri, position: Position) -> Option<Location> {
        let offset = self.position_to_offset(position)?;

        let entry = self
            .definition_entries
            .iter()
            .filter(|entry| entry.contains(offset))
            .min_by_key(|entry| (entry.len(), entry.usage.start))?;

        // Names bound by a path import resolve to the imported file.
        if let Some(location) = self
            .import_targets
            .get(&(entry.target.start, entry.target.end))
        {
            return Some(location.clone());
        }

        let range = self.span_to_range(entry.target);

        Some(Location {
            uri: uri.clone(),
            range,
        })
    }

    /// Produce text edits for renaming the symbol at the given position.
    pub fn rename_edits(&self, position: Position, new_name: &str) -> Option<Vec<TextEdit>> {
        let offset = self.position_to_offset(position)?;

        let base_entry = self
            .definition_entries
            .iter()
            .filter(|entry| entry.contains(offset))
            .min_by_key(|entry| (entry.len(), entry.usage.start))?;

        let target = base_entry.target;

        let mut seen = HashSet::new();
        let mut edits = Vec::new();

        for entry in &self.definition_entries {
            if entry.target == target && seen.insert((entry.usage.start, entry.usage.end)) {
                edits.push(TextEdit {
                    range: self.span_to_range(entry.usage),
                    new_text: new_name.to_string(),
                });
            }
        }

        if edits.is_empty() { None } else { Some(edits) }
    }

    /// Find all references to the symbol at the given position.
    pub fn references(
        &self,
        uri: &Uri,
        position: Position,
        include_declaration: bool,
    ) -> Option<Vec<Location>> {
        let offset = self.position_to_offset(position)?;

        let base_entry = self
            .definition_entries
            .iter()
            .filter(|entry| entry.contains(offset))
            .min_by_key(|entry| (entry.len(), entry.usage.start))?;

        let target = base_entry.target;

        let mut seen = HashSet::new();
        let mut locations = Vec::new();

        for entry in &self.definition_entries {
            if entry.target == target && seen.insert((entry.usage.start, entry.usage.end)) {
                locations.push(Location {
                    uri: uri.clone(),
                    range: self.span_to_range(entry.usage),
                });
            }
        }

        if include_declaration && seen.insert((target.start, target.end)) {
            locations.push(Location {
                uri: uri.clone(),
                range: self.span_to_range(target),
            });
        }

        if locations.is_empty() {
            None
        } else {
            Some(locations)
        }
    }

    fn build_indexes(&mut self, program: &TypedProgram, ast: Option<&Program>, source: &str) {
        self.hover_entries.clear();
        self.definition_entries.clear();
        self.type_definitions.clear();

        self.register_docs_from_generics();

        let mut scopes: Vec<HashMap<String, Span>> = vec![HashMap::new()];

        // Collect definitions, pairing typed and untyped for doc comment extraction
        let untyped_defs: Vec<_> = ast
            .map(|p| p.definitions.iter().collect())
            .unwrap_or_default();

        for (i, definition) in program.definitions.iter().enumerate() {
            let untyped_def = untyped_defs.get(i).copied();
            self.collect_definition(definition, &mut scopes, untyped_def, source);
        }

        self.document_symbols = self.collect_document_symbols(program);

        if let Some(program_ast) = ast {
            self.collect_type_annotations_from_ast(program_ast);
        }
    }

    /// Register doc comments and variant info from generic type definitions
    /// so that hover shows documentation and syntax-highlighted labels.
    fn register_docs_from_generics(&mut self) {
        for (name, def) in &self.generic_types {
            if let Some(doc) = &def.doc {
                self.enum_docs.insert(name.clone(), doc.clone());
            }
            for (variant_name, doc) in &def.variant_docs {
                self.enum_variant_docs
                    .insert(EnumVariantKey::new(name, variant_name), doc.clone());
            }
            // Register unit variant infos for pattern matching hover
            if let Type::Enum(e) = &def.ty {
                for variant in &e.variants {
                    if matches!(variant.kind, EnumVariantKind::Unit) {
                        self.enum_variant_infos.insert(
                            EnumVariantKey::new(name, variant.name.as_str()),
                            EnumVariantPayloadInfo::Unit,
                        );
                    }
                }
            }
        }
    }

    fn collect_definition(
        &mut self,
        definition: &TypedDefinition,
        scopes: &mut Vec<HashMap<String, Span>>,
        untyped: Option<&Spanned<untyped_ast::Definition>>,
        source: &str,
    ) {
        // Extract doc comment using CommentMap
        // The span now directly covers just the definition content (no comments)
        let doc = untyped.and_then(|u| self.comment_map.doc_comments(u.span, source));

        match definition {
            TypedDefinition::Contract => { /* Pure marker, no symbols or hover info. */ }
            TypedDefinition::Import(import) => self.collect_import(import),
            TypedDefinition::Function(function) => {
                self.collect_function(function, scopes, doc.clone());
            }
            TypedDefinition::Struct(definition) => {
                let untyped_struct = untyped.and_then(|u| match &u.node {
                    untyped_ast::Definition::Struct(s) => Some(s),
                    _ => None,
                });
                self.collect_struct(definition, untyped_struct, source, doc.clone());
            }
            TypedDefinition::Enum(definition) => {
                let untyped_enum = untyped.and_then(|u| match &u.node {
                    untyped_ast::Definition::Enum(e) => Some(e),
                    _ => None,
                });
                self.collect_enum(definition, untyped_enum, source, doc.clone());
            }
            TypedDefinition::Utxo(definition) => self.collect_utxo(definition, scopes),
            TypedDefinition::Token(definition) => self.collect_token(definition, scopes),
            TypedDefinition::Abi(definition) => {
                let untyped_abi = untyped.and_then(|u| match &u.node {
                    untyped_ast::Definition::Abi(a) => Some(a),
                    _ => None,
                });
                self.collect_abi(definition, untyped_abi, source, doc.clone());
            }
            TypedDefinition::Test(definition) => {
                self.collect_block(&definition.body, scopes);
            }
        }
    }

    fn collect_import(&mut self, import: &TypedImportDef) {
        for item in &import.items {
            if let Some(span) = item.local.opt_span() {
                self.definition_entries.push(DefinitionEntry {
                    usage: span,
                    target: span,
                });

                self.import_definitions
                    .insert(item.local.name.clone(), span);

                self.add_hover_span(span, &item.ty);
            }
        }
    }

    fn collect_struct(
        &mut self,
        definition: &TypedStructDef,
        untyped: Option<&untyped_ast::StructDef>,
        source: &str,
        doc: Option<String>,
    ) {
        if let Some(span) = definition.ty.name.opt_span() {
            self.definition_entries.push(DefinitionEntry {
                usage: span,
                target: span,
            });

            self.type_definitions
                .insert(definition.ty.name.to_string(), span);

            let ty = Type::Record(definition.ty.clone());
            self.add_hover_span_with_doc(span, &ty, doc.clone());

            self.struct_type_index.push(StructTypeEntry {
                name: definition.ty.name.to_string(),
                ty,
            });
        }

        // Store doc comment for type annotation hover
        if let Some(d) = doc {
            self.struct_docs.insert(definition.ty.name.to_string(), d);
        }

        self.struct_types.insert(
            definition.ty.name.to_string(),
            Type::Record(definition.ty.clone()),
        );

        {
            let entry = self
                .struct_field_definitions
                .entry(definition.ty.name.to_string())
                .or_default();
            let type_entry = self
                .struct_field_types
                .entry(definition.ty.name.to_string())
                .or_default();
            for field in &definition.ty.fields {
                if let Some(span) = field.name.opt_span() {
                    entry.insert(field.name.to_string(), span);
                }
                type_entry.insert(field.name.to_string(), field.ty.clone());
            }
        }

        // Extract field-level doc comments using untyped AST spans
        let untyped_fields = untyped.map(|u| &u.fields[..]).unwrap_or(&[]);
        for (field, untyped_field) in definition.ty.fields.iter().zip(untyped_fields.iter()) {
            let field_doc = self.comment_map.doc_comments(untyped_field.span, source);
            if let Some(span) = field.name.opt_span() {
                self.add_hover_span_with_doc(span, &field.ty, field_doc.clone());

                // Store field doc for use at field access sites
                if let Some(doc) = field_doc {
                    self.struct_field_docs
                        .entry(definition.ty.name.to_string())
                        .or_default()
                        .insert(field.name.to_string(), doc);
                }
            }
        }
    }

    fn collect_enum(
        &mut self,
        definition: &TypedEnumDef,
        untyped: Option<&untyped_ast::EnumDef>,
        source: &str,
        doc: Option<String>,
    ) {
        if let Some(span) = definition.ty.name.opt_span() {
            self.definition_entries.push(DefinitionEntry {
                usage: span,
                target: span,
            });

            self.type_definitions
                .insert(definition.ty.name.to_string(), span);

            self.add_hover_span_with_doc(span, &Type::Enum(definition.ty.clone()), doc.clone());
        }

        // Store doc comment for type annotation hover
        if let Some(d) = doc {
            self.enum_docs.insert(definition.ty.name.to_string(), d);
        }

        self.enum_types.insert(
            definition.ty.name.to_string(),
            Type::Enum(definition.ty.clone()),
        );

        {
            let entry = self
                .enum_variant_definitions
                .entry(definition.ty.name.to_string())
                .or_default();

            entry.clear();

            for variant in &definition.ty.variants {
                if let Some(span) = variant.name.opt_span() {
                    self.definition_entries.push(DefinitionEntry {
                        usage: span,
                        target: span,
                    });

                    entry.insert(variant.name.to_string(), span);
                }
            }
        }

        // Extract variant-level doc comments using untyped AST spans
        let untyped_variants = untyped.map(|u| &u.variants[..]).unwrap_or(&[]);
        for (variant, untyped_variant) in definition.ty.variants.iter().zip(untyped_variants.iter())
        {
            let variant_doc = self.comment_map.doc_comments(untyped_variant.span, source);
            let key = EnumVariantKey::new(definition.ty.name.as_str(), variant.name.as_str());

            let info = match &variant.kind {
                EnumVariantKind::Unit => {
                    self.enum_variant_field_definitions.remove(&key);
                    EnumVariantPayloadInfo::Unit
                }
                EnumVariantKind::Tuple(types) => {
                    self.enum_variant_field_definitions.remove(&key);
                    EnumVariantPayloadInfo::Tuple(types.clone())
                }
                EnumVariantKind::Struct(fields) => {
                    let info = EnumVariantPayloadInfo::Struct(
                        fields
                            .iter()
                            .map(|field| (field.name.to_string(), field.ty.clone()))
                            .collect(),
                    );
                    let mut field_hovers = Vec::new();
                    {
                        let def_entry = self
                            .enum_variant_field_definitions
                            .entry(key.clone())
                            .or_default();
                        def_entry.clear();
                        for field in fields {
                            if let Some(span) = field.name.opt_span() {
                                def_entry.insert(field.name.to_string(), span);
                                field_hovers.push((span, field.ty.clone()));
                            }
                        }
                    }
                    for (span, ty) in field_hovers {
                        self.add_hover_span(span, &ty);
                    }
                    info
                }
            };

            self.enum_variant_infos.insert(key.clone(), info.clone());

            // Store variant doc for use at variant usage sites
            if let Some(ref doc) = variant_doc {
                self.enum_variant_docs.insert(key, doc.clone());
            }

            if let Some(span) = variant.name.opt_span() {
                self.add_hover_label_with_doc(
                    span,
                    format_enum_variant_hover_from_info(
                        definition.ty.name.as_str(),
                        &variant.name.name,
                        &info,
                    ),
                    variant_doc,
                );
            }
        }
    }

    fn collect_utxo(&mut self, definition: &TypedUtxoDef, scopes: &mut Vec<HashMap<String, Span>>) {
        for part in &definition.parts {
            match part {
                TypedUtxoPart::Storage(vars) => {
                    let global = scopes.first_mut().unwrap();
                    for var in vars {
                        if let Some(span) = var.name.opt_span() {
                            global.insert(var.name.to_string(), span);
                            self.definition_entries.push(DefinitionEntry {
                                usage: span,
                                target: span,
                            });
                            self.add_hover_span(span, &var.ty);
                        }
                    }
                }
                TypedUtxoPart::Function(function) => {
                    self.collect_function(function, scopes, None);
                }
                TypedUtxoPart::AbiImpl {
                    abi: _,
                    span: _,
                    parts,
                } => {
                    for part in parts {
                        self.collect_function(part, scopes, None);
                    }
                }
            }
        }
    }

    fn collect_token(
        &mut self,
        definition: &TypedTokenDef,
        scopes: &mut Vec<HashMap<String, Span>>,
    ) {
        for part in &definition.parts {
            match part {
                TypedTokenPart::Storage(vars) => {
                    let global = scopes.first_mut().unwrap();
                    for var in vars {
                        if let Some(span) = var.name.opt_span() {
                            global.insert(var.name.to_string(), span);
                            self.definition_entries.push(DefinitionEntry {
                                usage: span,
                                target: span,
                            });
                            self.add_hover_span(span, &var.ty);
                        }
                    }
                }
                TypedTokenPart::Function(function) => {
                    self.collect_function(function, scopes, None);
                }
                TypedTokenPart::AbiImpl {
                    abi: _,
                    span: _,
                    parts,
                } => {
                    for part in parts {
                        self.collect_function(part, scopes, None);
                    }
                }
            }
        }
    }

    fn collect_abi(
        &mut self,
        definition: &TypedAbiDef,
        _untyped: Option<&untyped_ast::AbiDef>,
        source: &str,
        doc: Option<String>,
    ) {
        if let Some(span) = definition.ty.name.opt_span() {
            self.definition_entries.push(DefinitionEntry {
                usage: span,
                target: span,
            });

            // Add hover for ABI name with doc comment
            self.add_hover_label_with_doc(span, format!("abi {}", definition.ty.name), doc);
        }

        for part in &definition.functions {
            match part.ty.kind {
                FunctionKind::Emit => {
                    if let Some(span) = part.name.opt_span() {
                        self.definition_entries.push(DefinitionEntry {
                            usage: span,
                            target: span,
                        });

                        self.add_hover_label(span, format!("event {}", part.name));
                    }
                }
                FunctionKind::Raise => {
                    if let Some(span) = part.name.opt_span() {
                        self.definition_entries.push(DefinitionEntry {
                            usage: span,
                            target: span,
                        });

                        self.add_hover_label(span, format!("effect {}", part.name));
                    }
                }
                FunctionKind::Normal => {
                    let method_doc = self.comment_map.doc_comments(part.name.span, source);

                    let label = format!(
                        "fn {}{}",
                        part.name,
                        Type::Function(part.ty.clone()).compact_display()
                    );

                    // Store for field access hover on narrowed ABI variables
                    self.abi_method_info
                        .entry(definition.ty.name.to_string())
                        .or_default()
                        .insert(part.name.to_string(), (label.clone(), method_doc.clone()));

                    if let Some(span) = part.name.opt_span() {
                        self.definition_entries.push(DefinitionEntry {
                            usage: span,
                            target: span,
                        });

                        self.add_hover_label_with_doc(span, label, method_doc);
                    }
                }
                FunctionKind::Runtime => unreachable!(),
            }
        }
    }

    fn collect_function(
        &mut self,
        function: &TypedFunctionDef,
        scopes: &mut Vec<HashMap<String, Span>>,
        doc: Option<String>,
    ) {
        if let Some(span) = function.name.opt_span() {
            self.function_definitions
                .insert(function.name.to_string(), span);

            self.definition_entries.push(DefinitionEntry {
                usage: span,
                target: span,
            });

            // Format full function signature: fn(param1: Type1, param2: Type2) -> ReturnType
            // Use to_compact_string() to avoid expanding struct/enum definitions
            // Include effect prefix to match Type::Function display format
            let params = function
                .ty
                .params
                .iter()
                .map(|p| format!("{}: {}", p.name.name, p.ty.compact_display()))
                .collect::<Vec<_>>()
                .join(", ");
            let signature = format!("({}) -> {}", params, function.ty.result.compact_display());

            self.add_hover_label_with_doc(span, signature.clone(), doc.clone());

            // Store the doc for call-site lookups
            if let Some(d) = doc {
                self.function_docs
                    .insert(function.name.to_string(), (signature, d));
            }
        }

        scopes.push(HashMap::new());

        if let Some(scope) = scopes.last_mut() {
            for param in &function.ty.params {
                if let Some(span) = param.name.opt_span() {
                    scope.insert(param.name.to_string(), span);

                    self.definition_entries.push(DefinitionEntry {
                        usage: span,
                        target: span,
                    });

                    self.add_hover_span(span, &param.ty);
                }
            }
        }

        self.collect_block(&function.body, scopes);

        scopes.pop();
    }

    fn collect_statement(
        &mut self,
        statement: &TypedStatement,
        scopes: &mut Vec<HashMap<String, Span>>,
    ) {
        match statement {
            TypedStatement::VariableDeclaration {
                public: _,
                mutable: _,
                pattern,
                value,
                else_branch,
            } => {
                self.collect_expr(value, scopes);
                if let Some(block) = else_branch {
                    self.collect_block(block, scopes);
                }
                self.collect_pattern(pattern, scopes, Some(value.node.ty.clone()));
            }
            TypedStatement::Assignment { target, value } => {
                self.collect_expr(value, scopes);

                self.add_usage(target.span(), &target.name, scopes);

                if let Some(span) = target.opt_span() {
                    self.add_hover_span(span, &value.node.ty);
                }
            }
            TypedStatement::While { condition, body } => {
                self.collect_expr(condition, scopes);

                self.collect_block(body, scopes);
            }
            TypedStatement::Expression(expr) => self.collect_expr(expr, scopes),
            TypedStatement::Return(Some(expr)) => self.collect_expr(expr, scopes),
            TypedStatement::Return(None) => {}
            TypedStatement::Resume => {}
            TypedStatement::TryWith { subject, effects } => {
                self.collect_block(subject, scopes);
                for handler in effects {
                    self.collect_block(&handler.body, scopes);
                }
            }
        }
    }

    fn collect_block(&mut self, block: &TypedBlock, scopes: &mut Vec<HashMap<String, Span>>) {
        scopes.push(HashMap::new());

        for statement in &block.statements {
            self.collect_statement(statement, scopes);
        }

        if let Some(expr) = &block.tail_expression {
            self.collect_expr(expr, scopes);
        }

        scopes.pop();
    }

    fn collect_expr(&mut self, expr: &Spanned<TypedExpr>, scopes: &mut Vec<HashMap<String, Span>>) {
        let doc = self.doc_for_type(&expr.node.ty);
        self.add_hover_label_with_doc(expr.span, expr.node.ty.compact_display().to_string(), doc);

        match &expr.node.kind {
            TypedExprKind::ScopedName { name, .. } => {
                // TODO: handle scoping properly
                let name = name.last().unwrap();
                let usage_span = name.span_or(expr.span);
                self.add_usage(usage_span, name.as_str(), scopes);
            }
            TypedExprKind::Unary { expr: inner, .. } => self.collect_expr(inner, scopes),
            TypedExprKind::Binary { left, right, .. } => {
                self.collect_expr(left, scopes);

                self.collect_expr(right, scopes);
            }
            TypedExprKind::Grouping(inner) => self.collect_expr(inner, scopes),
            TypedExprKind::Tuple(items) => {
                for item in items {
                    self.collect_expr(item, scopes);
                }
            }
            TypedExprKind::Literal(_) => {}
            TypedExprKind::StructConstructor {
                name,
                fields,
                enum_variant: _,
            } => {
                // TODO: handle scoping properly
                let name = name.last().unwrap();
                self.add_type_usage(name.opt_span(), &name.name);

                // Add hover for struct name with doc comment
                if let Some(span) = name.opt_span()
                    && let Some(ty) = self.struct_types.get(&name.name).cloned()
                {
                    let struct_doc = self.struct_docs.get(&name.name).cloned();
                    self.add_hover_span_with_doc(span, &ty, struct_doc);
                }

                for field in fields {
                    self.collect_struct_literal_field(&name.name, field, scopes);
                }
            }
            TypedExprKind::FieldAccess { target, field } => {
                self.collect_expr(target, scopes);
                self.add_field_access_usage(field.opt_span(), &target.node.ty, &field.name);

                // Add hover with doc comment for field access
                if let Some(field_span) = field.opt_span() {
                    if let Type::Abi(ref abi) = target.node.ty {
                        // ABI method access — show method signature with doc comment
                        if let Some((label, doc)) = self
                            .abi_method_info
                            .get(abi.name.as_str())
                            .and_then(|methods| methods.get(&field.name))
                        {
                            self.add_hover_label_with_doc(field_span, label.clone(), doc.clone());
                        }
                    } else if let Some(struct_name) =
                        self.find_struct_name_for_type(&target.node.ty)
                    {
                        // Struct field access
                        let field_type = self.lookup_struct_field_type(&struct_name, &field.name);
                        let field_doc = self
                            .struct_field_docs
                            .get(&struct_name)
                            .and_then(|fields| fields.get(&field.name))
                            .cloned();

                        if let Some(ty) = field_type {
                            self.add_hover_span_with_doc(field_span, &ty, field_doc);
                        }
                    }
                }
            }
            TypedExprKind::Block(block) => self.collect_block(block, scopes),
            TypedExprKind::If {
                branches,
                else_branch,
            } => {
                for (condition, then_branch) in branches {
                    match condition {
                        TypedIfCondition::Bool(condition) => {
                            self.collect_expr(condition, scopes);
                        }
                        TypedIfCondition::Is {
                            name,
                            original_type,
                            abi,
                            abi_name_span,
                        } => {
                            // Hover on the variable shows its original type
                            if let Some(span) = name.opt_span() {
                                self.add_hover_span(span, original_type);
                            }
                            // Hover on the ABI name shows the ABI definition label
                            if *abi_name_span != DUMMY_SPAN {
                                self.add_hover_label(*abi_name_span, format!("abi {}", abi.name));
                            }
                        }
                    }
                    self.collect_block(then_branch, scopes);
                }

                if let Some(block) = else_branch {
                    self.collect_block(block, scopes);
                }
            }
            TypedExprKind::Match { scrutinee, arms } => {
                self.collect_expr(scrutinee, scopes);

                for arm in arms {
                    self.collect_match_arm(arm, scopes, scrutinee.node.ty.clone());
                }
            }
            TypedExprKind::Yield { abis } => {
                for abi in abis {
                    self.add_usage(expr.span, abi.name.as_str(), scopes);
                }
            }
            TypedExprKind::Call { callee, args } => {
                // Check if callee is an identifier to look up function doc
                if let TypedExprKind::ScopedName { name, .. } = &callee.node.kind {
                    // TODO: handle scoping properly
                    let identifier = name.last().unwrap();
                    if let Some((signature, doc)) =
                        self.function_docs.get(&identifier.name).cloned()
                    {
                        let usage_span = identifier.span_or(callee.span);
                        self.add_hover_label_with_doc(usage_span, signature, Some(doc));
                        self.add_usage(usage_span, &identifier.name, scopes);
                    } else {
                        self.collect_expr(callee, scopes);
                    }
                } else {
                    self.collect_expr(callee, scopes);
                }

                for arg in args {
                    self.collect_expr(arg, scopes);
                }
            }
            TypedExprKind::Disclose { expr: inner }
            | TypedExprKind::Upcast { expr: inner }
            | TypedExprKind::Downcast { expr: inner } => {
                self.collect_expr(inner, scopes);
            }
            TypedExprKind::Emit { callee, args } => {
                self.collect_expr(callee, scopes);
                for arg in args {
                    self.collect_expr(arg, scopes);
                }
            }
            TypedExprKind::Raise { callee, args } => {
                self.collect_expr(callee, scopes);
                for arg in args {
                    self.collect_expr(arg, scopes);
                }
            }
            TypedExprKind::Runtime { callee, args } => {
                self.collect_expr(callee, scopes);
                for arg in args {
                    self.collect_expr(arg, scopes);
                }
            }
            TypedExprKind::Error => {}
        }
    }

    fn collect_match_arm(
        &mut self,
        arm: &TypedMatchArm,
        scopes: &mut Vec<HashMap<String, Span>>,
        scrutinee_ty: Type,
    ) {
        scopes.push(HashMap::new());

        self.collect_pattern(&arm.pattern, scopes, Some(scrutinee_ty));

        self.collect_block(&arm.body, scopes);

        scopes.pop();
    }

    fn collect_pattern(
        &mut self,
        pattern: &TypedPattern,
        scopes: &mut Vec<HashMap<String, Span>>,
        expected_ty: Option<Type>,
    ) {
        match pattern {
            TypedPattern::Binding(identifier) => {
                if let Some(span) = identifier.opt_span() {
                    self.definition_entries.push(DefinitionEntry {
                        usage: span,
                        target: span,
                    });

                    if let Some(scope) = scopes.last_mut() {
                        scope.insert(identifier.name.clone(), span);
                    }

                    if let Some(ty) = expected_ty.as_ref() {
                        self.add_hover_span(span, ty);
                    }
                }
            }
            TypedPattern::Wildcard => {
                // Wildcard patterns don't introduce bindings or references
            }
            TypedPattern::Literal(_) => {
                // Literal patterns don't introduce bindings or references
            }
            TypedPattern::Struct { name, fields } => {
                // TODO: in `Foo::Bar`, add usage for `Foo` too
                let name = name.last().unwrap();
                self.add_type_usage(name.opt_span(), &name.name);

                // Add hover for struct name with doc comment
                if let Some(span) = name.opt_span()
                    && let Some(ty) = self.struct_types.get(&name.name).cloned()
                {
                    let struct_doc = self.struct_docs.get(&name.name).cloned();
                    self.add_hover_span_with_doc(span, &ty, struct_doc);
                }

                for field in fields {
                    self.add_struct_field_usage(
                        field.name.opt_span(),
                        &name.name,
                        &field.name.name,
                    );

                    let field_ty = self.lookup_struct_field_type(&name.name, &field.name.name);

                    if let Some(span) = field.name.opt_span()
                        && let Some(ty) = field_ty.as_ref()
                    {
                        self.add_hover_span(span, ty);
                    }

                    self.collect_pattern(&field.pattern, scopes, field_ty);
                }
            }
            TypedPattern::Tuple { .. } => {
                // TODO
            }
            TypedPattern::AnonTuple { fields } => {
                let item_tys: Vec<Option<Type>> = match expected_ty.as_ref() {
                    Some(Type::Tuple(items)) => items.iter().cloned().map(Some).collect(),
                    _ => vec![None; fields.len()],
                };
                for (field, ty) in fields.iter().zip(item_tys) {
                    self.collect_pattern(field, scopes, ty);
                }
            }
            TypedPattern::Constant { .. } => {
                // TODO
            }
        }
    }

    fn collect_struct_literal_field(
        &mut self,
        struct_name: &str,
        field: &TypedStructFieldInitializer,
        scopes: &mut Vec<HashMap<String, Span>>,
    ) {
        self.collect_expr(&field.value, scopes);

        self.add_struct_field_usage(field.name.opt_span(), struct_name, &field.name.name);
    }

    fn add_hover_span(&mut self, span: Span, ty: &Type) {
        self.add_hover_span_with_doc(span, ty, None);
    }

    fn add_hover_span_with_doc(&mut self, span: Span, ty: &Type, doc: Option<String>) {
        if span.end <= span.start {
            return;
        }

        self.hover_entries.push(HoverEntry {
            span,
            label: ty.to_string(),
            doc,
        });
    }

    fn add_hover_label(&mut self, span: Span, label: impl Into<String>) {
        self.add_hover_label_with_doc(span, label, None);
    }

    fn add_hover_label_with_doc(
        &mut self,
        span: Span,
        label: impl Into<String>,
        doc: Option<String>,
    ) {
        if span.end <= span.start {
            return;
        }

        self.hover_entries.push(HoverEntry {
            span,
            label: label.into(),
            doc,
        });
    }

    fn add_usage(&mut self, span: Span, name: &str, scopes: &[HashMap<String, Span>]) {
        if span == DUMMY_SPAN {
            return;
        }

        if let Some(target_span) = self.lookup_definition(name, scopes) {
            self.definition_entries.push(DefinitionEntry {
                usage: span,
                target: target_span,
            });
        }
    }

    fn add_type_usage(&mut self, span: Option<Span>, name: &str) {
        let Some(usage_span) = span else { return };

        if let Some(target_span) = self.type_definitions.get(name).copied() {
            self.definition_entries.push(DefinitionEntry {
                usage: usage_span,
                target: target_span,
            });
        }
    }

    fn add_struct_field_usage(&mut self, span: Option<Span>, struct_name: &str, field_name: &str) {
        let Some(usage_span) = span else { return };

        if let Some(target_span) = self
            .struct_field_definitions
            .get(struct_name)
            .and_then(|fields| fields.get(field_name))
        {
            self.definition_entries.push(DefinitionEntry {
                usage: usage_span,
                target: *target_span,
            });
        }
    }

    fn add_enum_variant_field_usage(
        &mut self,
        span: Option<Span>,
        enum_name: &str,
        variant_name: &str,
        field_name: &str,
    ) {
        let Some(usage_span) = span else { return };

        let key = EnumVariantKey::new(enum_name, variant_name);
        if let Some(target_span) = self
            .enum_variant_field_definitions
            .get(&key)
            .and_then(|fields| fields.get(field_name))
        {
            self.definition_entries.push(DefinitionEntry {
                usage: usage_span,
                target: *target_span,
            });
        }
    }

    fn add_enum_variant_usage(&mut self, span: Option<Span>, enum_name: &str, variant_name: &str) {
        let Some(usage_span) = span else { return };

        if let Some(target_span) = self
            .enum_variant_definitions
            .get(enum_name)
            .and_then(|variants| variants.get(variant_name))
        {
            self.definition_entries.push(DefinitionEntry {
                usage: usage_span,
                target: *target_span,
            });
        }
    }

    fn add_field_access_usage(&mut self, span: Option<Span>, ty: &Type, field_name: &str) {
        let Some(usage_span) = span else { return };

        let method = match ty {
            Type::Utxo(utxo) => utxo
                .public_methods
                .iter()
                .chain(utxo.always_abis.iter().flat_map(|abi| &abi.methods))
                .find(|method| method.name.as_str() == field_name),
            Type::Token(token) => token
                .methods
                .iter()
                .find(|method| method.name.as_str() == field_name),
            _ => None,
        };
        if let Some(method) = method {
            if let Some(target) = method.name.opt_span() {
                self.definition_entries.push(DefinitionEntry {
                    usage: usage_span,
                    target,
                });
            }
            self.add_hover_span(usage_span, &Type::Function(method.ty.clone()));
        }
        if !matches!(ty, Type::Record(_)) {
            return;
        }

        for entry in &self.struct_type_index {
            if entry.ty == *ty
                && let Some(target_span) = self
                    .struct_field_definitions
                    .get(&entry.name)
                    .and_then(|fields| fields.get(field_name))
            {
                self.definition_entries.push(DefinitionEntry {
                    usage: usage_span,
                    target: *target_span,
                });

                break;
            }
        }
    }

    fn lookup_struct_field_type(&self, struct_name: &str, field_name: &str) -> Option<Type> {
        self.struct_field_types
            .get(struct_name)
            .and_then(|fields| fields.get(field_name))
            .cloned()
    }

    /// Find the struct name for a given type by checking the `struct_type_index`.
    fn find_struct_name_for_type(&self, ty: &Type) -> Option<String> {
        if !matches!(ty, Type::Record(_)) {
            return None;
        }

        self.struct_type_index
            .iter()
            .find(|entry| &entry.ty == ty)
            .map(|entry| entry.name.clone())
    }

    /// Look up the doc comment for a type (struct or enum).
    fn doc_for_type(&self, ty: &Type) -> Option<String> {
        if let Some(struct_name) = self.find_struct_name_for_type(ty) {
            return self.struct_docs.get(&struct_name).cloned();
        }

        if matches!(ty, Type::Enum(_)) {
            return self
                .enum_types
                .iter()
                .find(|(_, enum_ty)| *enum_ty == ty)
                .and_then(|(name, _)| self.enum_docs.get(name))
                .cloned();
        }

        None
    }

    fn lookup_enum_struct_field_type(
        &self,
        enum_name: &str,
        variant_name: &str,
        field_name: &str,
    ) -> Option<Type> {
        match self
            .enum_variant_infos
            .get(&EnumVariantKey::new(enum_name, variant_name))
        {
            Some(EnumVariantPayloadInfo::Struct(fields)) => fields
                .iter()
                .find(|(name, _)| name == field_name)
                .map(|(_, ty)| ty.clone()),
            _ => None,
        }
    }

    fn lookup_enum_tuple_types(&self, enum_name: &str, variant_name: &str) -> Option<Vec<Type>> {
        match self
            .enum_variant_infos
            .get(&EnumVariantKey::new(enum_name, variant_name))
        {
            Some(EnumVariantPayloadInfo::Tuple(types)) => Some(types.clone()),
            _ => None,
        }
    }

    fn collect_type_annotations_from_ast(&mut self, program: &Program) {
        for definition in &program.definitions {
            match &definition.node {
                untyped_ast::Definition::Contract => {
                    // `contract;` has no annotations.
                }
                untyped_ast::Definition::Import(_) => {
                    // Imports don't have type annotations to collect
                }
                untyped_ast::Definition::Function(function) => {
                    self.collect_type_annotation_function(function);
                }
                untyped_ast::Definition::Struct(definition) => {
                    for field in &definition.fields {
                        self.collect_type_annotation_node(&field.ty);
                    }
                }
                untyped_ast::Definition::Enum(definition) => {
                    for variant in &definition.variants {
                        match &variant.payload {
                            untyped_ast::EnumVariantPayload::Unit => {}
                            untyped_ast::EnumVariantPayload::Tuple(types) => {
                                for ty in types {
                                    self.collect_type_annotation_node(ty);
                                }
                            }
                            untyped_ast::EnumVariantPayload::Struct(fields) => {
                                for field in fields {
                                    self.collect_type_annotation_node(&field.ty);
                                }
                            }
                        }
                    }
                }
                untyped_ast::Definition::Utxo(definition) => {
                    for part in &definition.parts {
                        match part {
                            untyped_ast::UtxoPart::Storage(vars) => {
                                for var in vars {
                                    self.collect_type_annotation_node(&var.ty);
                                }
                            }
                            untyped_ast::UtxoPart::Function(function) => {
                                self.collect_type_annotation_function(function);
                            }
                            untyped_ast::UtxoPart::AbiImpl { abi: _, parts } => {
                                for part in parts {
                                    self.collect_type_annotation_function(part);
                                }
                            }
                        }
                    }
                }
                untyped_ast::Definition::Abi(definition) => {
                    for part in &definition.parts {
                        match part {
                            untyped_ast::AbiPart::Event(event) => {
                                for param in &event.params {
                                    self.collect_type_annotation_node(&param.ty);
                                }
                            }
                            untyped_ast::AbiPart::Effect(effect) => {
                                for param in &effect.params {
                                    self.collect_type_annotation_node(&param.ty);
                                }
                                if let Some(ret) = &effect.return_type {
                                    self.collect_type_annotation_node(ret);
                                }
                            }
                            untyped_ast::AbiPart::FnDecl(decl) => {
                                for param in &decl.params {
                                    self.collect_type_annotation_node(&param.ty);
                                }
                                if let Some(ret) = &decl.return_type {
                                    self.collect_type_annotation_node(ret);
                                }
                            }
                        }
                    }
                }
                untyped_ast::Definition::Token(definition) => {
                    for part in &definition.parts {
                        match part {
                            untyped_ast::TokenPart::Storage(vars) => {
                                for var in vars {
                                    self.collect_type_annotation_node(&var.ty);
                                }
                            }
                            untyped_ast::TokenPart::Function(function) => {
                                self.collect_type_annotation_function(function);
                            }
                            untyped_ast::TokenPart::AbiImpl { abi: _, parts } => {
                                for part in parts {
                                    self.collect_type_annotation_function(part);
                                }
                            }
                        }
                    }
                }
                untyped_ast::Definition::Test(definition) => {
                    self.collect_block_annotations_from_ast(&definition.body);
                }
            }
        }
    }

    fn collect_type_annotation_function(&mut self, function: &FunctionDef) {
        for param in &function.params {
            self.collect_type_annotation_node(&param.ty);
        }
        if let Some(ret) = &function.return_type {
            self.collect_type_annotation_node(ret);
        }
        self.collect_block_annotations_from_ast(&function.body);
    }

    fn collect_block_annotations_from_ast(&mut self, block: &untyped_ast::Block) {
        for statement in &block.statements {
            self.collect_statement_annotations_from_ast(&statement.node);
        }
    }

    fn collect_statement_annotations_from_ast(&mut self, statement: &untyped_ast::Statement) {
        match statement {
            untyped_ast::Statement::VariableDeclaration {
                ty,
                value,
                else_branch,
                ..
            } => {
                if let Some(ty) = ty {
                    self.collect_type_annotation_node(ty);
                }
                self.collect_expr_annotations_from_ast(&value.node);
                if let Some(block) = else_branch {
                    self.collect_block_annotations_from_ast(block);
                }
            }
            untyped_ast::Statement::While { body, .. } => {
                self.collect_block_annotations_from_ast(body);
            }
            untyped_ast::Statement::Expression(expr) => {
                self.collect_expr_annotations_from_ast(&expr.node);
            }
            untyped_ast::Statement::Return(Some(expr)) => {
                self.collect_expr_annotations_from_ast(&expr.node);
            }
            untyped_ast::Statement::Return(None) => {}
            untyped_ast::Statement::Resume { .. } => {}
            untyped_ast::Statement::Assignment { target: _, value } => {
                self.collect_expr_annotations_from_ast(&value.node);
            }
            untyped_ast::Statement::TryWith { subject, effects } => {
                self.collect_block_annotations_from_ast(subject);
                for handler in effects {
                    self.collect_block_annotations_from_ast(&handler.body);
                }
            }
        }
    }

    fn collect_expr_annotations_from_ast(&mut self, expr: &untyped_ast::Expr) {
        match expr {
            untyped_ast::Expr::Block(block) => self.collect_block_annotations_from_ast(block),
            untyped_ast::Expr::If {
                branches,
                else_branch,
            } => {
                for (_, block) in branches {
                    self.collect_block_annotations_from_ast(block);
                }
                if let Some(block) = else_branch {
                    self.collect_block_annotations_from_ast(block);
                }
            }
            untyped_ast::Expr::Match { scrutinee, arms } => {
                self.collect_expr_annotations_from_ast(&scrutinee.node);
                for arm in arms {
                    self.collect_block_annotations_from_ast(&arm.body);
                }
            }
            untyped_ast::Expr::Disclose { expr } => {
                self.collect_expr_annotations_from_ast(&expr.node);
            }
            _ => {}
        }
    }

    fn collect_type_annotation_node(&mut self, annotation: &TypeAnnotation) {
        match annotation {
            TypeAnnotation::Named { name, generics } => {
                let last = name.last().unwrap();
                self.add_type_usage(last.opt_span(), &last.name);

                if let Some(span) = last.opt_span()
                    && let Some(label) = self.type_label_for_name(&last.name)
                {
                    // Look up doc comment for struct or enum types
                    let doc = self
                        .struct_docs
                        .get(&last.name)
                        .or_else(|| self.enum_docs.get(&last.name))
                        .cloned();
                    self.add_hover_label_with_doc(span, label, doc);
                }

                for generic in generics {
                    self.collect_type_annotation_node(generic);
                }
            }
            TypeAnnotation::Tuple { items, .. } => {
                for item in items {
                    self.collect_type_annotation_node(item);
                }
            }
        }
    }

    fn type_label_for_name(&self, name: &str) -> Option<String> {
        // Generic types: show generic definition with named params (e.g. `enum Option<T> { ... }`)
        if let Some(def) = self.generic_types.get(name) {
            return Some(
                def.ty
                    .display_with_params(&def.param_name_map())
                    .to_string(),
            );
        }
        match name {
            "i64" => Some(Type::int().to_string()),
            "bool" => Some(Type::bool().to_string()),
            "()" => Some(Type::unit().to_string()),
            _ => self
                .struct_types
                .get(name)
                .or_else(|| self.enum_types.get(name))
                .map(ToString::to_string),
        }
    }

    /// Resolve and add hover for an enum variant, trying generic param labels,
    /// then indexed variant info, then a concrete type fallback.
    fn add_variant_hover(
        &mut self,
        span: Option<Span>,
        enum_name: &str,
        variant_name: &str,
        fallback_ty: Option<&Type>,
    ) {
        let Some(span) = span else { return };

        let label = self
            .generic_variant_label(enum_name, variant_name)
            .or_else(|| self.enum_variant_label_from_maps(enum_name, variant_name))
            .or_else(|| {
                fallback_ty.and_then(|ty| Self::enum_variant_label_from_type(ty, variant_name))
            });

        if let Some(label) = label {
            let key = EnumVariantKey::new(enum_name, variant_name);
            let variant_doc = self.enum_variant_docs.get(&key).cloned();
            self.add_hover_label_with_doc(span, label, variant_doc);
        }
    }

    /// Add hover for an enum type name, preferring the generic definition (e.g. `enum Option<T> { ... }`)
    /// over a concrete instantiation (e.g. `enum Option<i64> { ... }`).
    fn add_generic_or_concrete_type_hover(
        &mut self,
        span: Span,
        name: &str,
        fallback_ty: Option<&Type>,
        doc: Option<String>,
    ) {
        if let Some(def) = self.generic_types.get(name) {
            let label = def
                .ty
                .display_with_params(&def.param_name_map())
                .to_string();
            self.add_hover_label_with_doc(span, label, doc);
        } else {
            let ty = self.enum_types.get(name).or(fallback_ty).cloned();
            if let Some(ty) = ty {
                self.add_hover_span_with_doc(span, &ty, doc);
            }
        }
    }

    fn enum_variant_label_from_maps(&self, enum_name: &str, variant_name: &str) -> Option<String> {
        self.enum_variant_infos
            .get(&EnumVariantKey::new(enum_name, variant_name))
            .map(|info| format_enum_variant_hover_from_info(enum_name, variant_name, info))
    }

    /// Get variant label from generic type definition using named type params.
    fn generic_variant_label(&self, enum_name: &str, variant_name: &str) -> Option<String> {
        let def = self.generic_types.get(enum_name)?;
        let params = def.param_name_map();
        let Type::Enum(enum_type) = &def.ty else {
            return None;
        };
        format_variant_with_params(enum_type.name.as_str(), enum_type, variant_name, &params)
    }

    /// Extract variant label from a concrete `Type::Enum` value.
    fn enum_variant_label_from_type(ty: &Type, variant_name: &str) -> Option<String> {
        let Type::Enum(enum_type) = ty else {
            return None;
        };
        let variant = enum_type
            .variants
            .iter()
            .find(|v| v.name.as_str() == variant_name)?;
        let info = match &variant.kind {
            EnumVariantKind::Unit => EnumVariantPayloadInfo::Unit,
            EnumVariantKind::Tuple(types) => EnumVariantPayloadInfo::Tuple(types.clone()),
            EnumVariantKind::Struct(fields) => EnumVariantPayloadInfo::Struct(
                fields
                    .iter()
                    .map(|f| (f.name.to_string(), f.ty.clone()))
                    .collect(),
            ),
        };
        Some(format_enum_variant_hover_from_info(
            enum_type.name.as_str(),
            variant_name,
            &info,
        ))
    }

    /// Extract tuple payload types from a concrete `Type::Enum` value.
    fn enum_variant_tuple_types_from_type(ty: &Type, variant_name: &str) -> Option<Vec<Type>> {
        let Type::Enum(enum_type) = ty else {
            return None;
        };
        let variant = enum_type
            .variants
            .iter()
            .find(|v| v.name.as_str() == variant_name)?;
        match &variant.kind {
            EnumVariantKind::Tuple(types) => Some(types.clone()),
            _ => None,
        }
    }

    fn lookup_definition(&self, name: &str, scopes: &[HashMap<String, Span>]) -> Option<Span> {
        // Check local scopes first (variables, parameters)
        for scope in scopes.iter().rev() {
            if let Some(span) = scope.get(name) {
                return Some(*span);
            }
        }

        // Check function definitions
        if let Some(span) = self.function_definitions.get(name) {
            return Some(*span);
        }

        // Check imported names
        if let Some(span) = self.import_definitions.get(name) {
            return Some(*span);
        }

        None
    }

    fn span_to_range(&self, span: Span) -> Range {
        Range {
            start: self.offset_to_position(span.start),
            end: self.offset_to_position(span.end),
        }
    }

    fn position_to_offset(&self, position: Position) -> Option<usize> {
        let line = position.line as usize;

        if line >= self.rope.len_lines() {
            return None;
        }

        let line_start = self.rope.line_to_char(line);

        let line_length = self.rope.line(line).len_chars();

        let column = position.character as usize;

        let clamped_column = column.min(line_length);

        Some(line_start + clamped_column)
    }

    fn offset_to_position(&self, offset: usize) -> Position {
        offset_to_position_in(&self.rope, offset)
    }

    fn collect_document_symbols(&self, program: &TypedProgram) -> Vec<DocumentSymbol> {
        program
            .definitions
            .iter()
            .filter_map(|definition| match definition {
                TypedDefinition::Contract | TypedDefinition::Import(_) => None,
                TypedDefinition::Function(function) => self.function_symbol(function),
                TypedDefinition::Struct(definition) => self.struct_symbol(definition),
                TypedDefinition::Enum(definition) => self.enum_symbol(definition),
                TypedDefinition::Utxo(definition) => self.utxo_symbol(definition),
                TypedDefinition::Token(definition) => self.token_symbol(definition),
                TypedDefinition::Abi(definition) => self.abi_symbol(definition),
                TypedDefinition::Test(definition) => None,
            })
            .collect()
    }

    fn function_symbol(&self, function: &TypedFunctionDef) -> Option<DocumentSymbol> {
        let name_span = function.name.opt_span()?;

        #[allow(deprecated)]
        let symbol = DocumentSymbol {
            name: function.name.to_string(),
            detail: None,
            kind: SymbolKind::FUNCTION,
            tags: None,
            deprecated: None,
            range: self.span_to_range(name_span),
            selection_range: self.span_to_range(name_span),
            children: None,
        };

        Some(symbol)
    }

    fn struct_symbol(&self, definition: &TypedStructDef) -> Option<DocumentSymbol> {
        let name_span = definition.ty.name.opt_span()?;
        let mut children = Vec::new();
        for field in &definition.ty.fields {
            if let Some(span) = field.name.opt_span() {
                #[allow(deprecated)]
                let child = DocumentSymbol {
                    name: field.name.to_string(),
                    detail: Some(field.ty.to_string()),
                    kind: SymbolKind::FIELD,
                    tags: None,
                    deprecated: None,
                    range: self.span_to_range(span),
                    selection_range: self.span_to_range(span),
                    children: None,
                };
                children.push(child);
            }
        }

        #[allow(deprecated)]
        let symbol = DocumentSymbol {
            name: definition.ty.name.to_string(),
            detail: Some(Type::Record(definition.ty.clone()).to_string()),
            kind: SymbolKind::STRUCT,
            tags: None,
            deprecated: None,
            range: self.span_to_range(name_span),
            selection_range: self.span_to_range(name_span),
            children: if children.is_empty() {
                None
            } else {
                Some(children)
            },
        };

        Some(symbol)
    }

    fn enum_symbol(&self, definition: &TypedEnumDef) -> Option<DocumentSymbol> {
        let name_span = definition.ty.name.opt_span()?;
        let mut children = Vec::new();
        for variant in &definition.ty.variants {
            if let Some(span) = variant.name.opt_span() {
                let detail = match &variant.kind {
                    EnumVariantKind::Unit => None,
                    EnumVariantKind::Tuple(types) => {
                        if types.is_empty() {
                            Some("()".to_string())
                        } else {
                            Some(
                                types
                                    .iter()
                                    .map(ToString::to_string)
                                    .collect::<Vec<_>>()
                                    .join(", "),
                            )
                        }
                    }
                    EnumVariantKind::Struct(fields) => {
                        if fields.is_empty() {
                            Some("{ }".to_string())
                        } else {
                            Some(
                                fields
                                    .iter()
                                    .map(|field| format!("{}: {}", field.name.name, field.ty))
                                    .collect::<Vec<_>>()
                                    .join(", "),
                            )
                        }
                    }
                };
                #[allow(deprecated)]
                let child = DocumentSymbol {
                    name: variant.name.to_string(),
                    detail,
                    kind: SymbolKind::ENUM_MEMBER,
                    tags: None,
                    deprecated: None,
                    range: self.span_to_range(span),
                    selection_range: self.span_to_range(span),
                    children: None,
                };
                children.push(child);
            }
        }

        #[allow(deprecated)]
        let symbol = DocumentSymbol {
            name: definition.ty.name.to_string(),
            detail: Some(Type::Enum(definition.ty.clone()).to_string()),
            kind: SymbolKind::ENUM,
            tags: None,
            deprecated: None,
            range: self.span_to_range(name_span),
            selection_range: self.span_to_range(name_span),
            children: if children.is_empty() {
                None
            } else {
                Some(children)
            },
        };

        Some(symbol)
    }

    fn utxo_symbol(&self, definition: &TypedUtxoDef) -> Option<DocumentSymbol> {
        let name_span = definition.name.opt_span()?;
        let mut children = Vec::new();
        for part in &definition.parts {
            match part {
                TypedUtxoPart::Storage(vars) => {
                    for var in vars {
                        if let Some(span) = var.name.opt_span() {
                            #[allow(deprecated)]
                            let child = DocumentSymbol {
                                name: var.name.to_string(),
                                detail: Some(var.ty.to_string()),
                                kind: SymbolKind::ENUM_MEMBER,
                                tags: None,
                                deprecated: None,
                                range: self.span_to_range(span),
                                selection_range: self.span_to_range(span),
                                children: None,
                            };
                            children.push(child);
                        }
                    }
                }
                TypedUtxoPart::Function(function) => {
                    children.extend(self.function_symbol(function));
                }
                TypedUtxoPart::AbiImpl { abi, span, parts } => {
                    let impl_children = parts
                        .iter()
                        .filter_map(|function| self.function_symbol(function))
                        .collect::<Vec<_>>();
                    children.push(DocumentSymbol {
                        name: Type::Abi(abi.clone()).compact_display().to_string(),
                        detail: Some(Type::Abi(abi.clone()).to_string()),
                        kind: SymbolKind::INTERFACE,
                        tags: None,
                        #[allow(deprecated)]
                        deprecated: None,
                        range: self.span_to_range(*span),
                        selection_range: self.span_to_range(*span),
                        children: Some(impl_children),
                    });
                }
            }
        }

        #[allow(deprecated)]
        let symbol = DocumentSymbol {
            name: definition.name.to_string(),
            detail: None,
            kind: SymbolKind::CLASS,
            tags: None,
            deprecated: None,
            range: self.span_to_range(name_span),
            selection_range: self.span_to_range(name_span),
            children: if children.is_empty() {
                None
            } else {
                Some(children)
            },
        };

        Some(symbol)
    }

    fn token_symbol(&self, definition: &TypedTokenDef) -> Option<DocumentSymbol> {
        let name_span = definition.name.opt_span()?;
        let mut children = Vec::new();
        for part in &definition.parts {
            match part {
                TypedTokenPart::Storage(vars) => {
                    for var in vars {
                        if let Some(span) = var.name.opt_span() {
                            #[allow(deprecated)]
                            let child = DocumentSymbol {
                                name: var.name.to_string(),
                                detail: Some(var.ty.to_string()),
                                kind: SymbolKind::ENUM_MEMBER,
                                tags: None,
                                deprecated: None,
                                range: self.span_to_range(span),
                                selection_range: self.span_to_range(span),
                                children: None,
                            };
                            children.push(child);
                        }
                    }
                }
                TypedTokenPart::Function(function) => {
                    children.extend(self.function_symbol(function));
                }
                TypedTokenPart::AbiImpl { abi, span, parts } => {
                    let impl_children = parts
                        .iter()
                        .flat_map(|function| self.function_symbol(function))
                        .collect::<Vec<_>>();
                    children.push(DocumentSymbol {
                        name: Type::Abi(abi.clone()).compact_display().to_string(),
                        detail: Some(Type::Abi(abi.clone()).to_string()),
                        kind: SymbolKind::INTERFACE,
                        tags: None,
                        #[allow(deprecated)]
                        deprecated: None,
                        range: self.span_to_range(*span),
                        selection_range: self.span_to_range(*span),
                        children: Some(impl_children),
                    });
                }
            }
        }

        #[allow(deprecated)]
        let symbol = DocumentSymbol {
            name: definition.name.to_string(),
            detail: None,
            kind: SymbolKind::CLASS,
            tags: None,
            deprecated: None,
            range: self.span_to_range(name_span),
            selection_range: self.span_to_range(name_span),
            children: if children.is_empty() {
                None
            } else {
                Some(children)
            },
        };

        Some(symbol)
    }

    fn abi_symbol(&self, definition: &TypedAbiDef) -> Option<DocumentSymbol> {
        let name_span = definition.ty.name.opt_span()?;
        let mut children = Vec::new();

        for part in &definition.functions {
            match part.ty.kind {
                FunctionKind::Emit => {
                    if let Some(span) = part.name.opt_span() {
                        let detail = Type::Function(part.ty.clone()).to_string();

                        #[allow(deprecated)]
                        let child = DocumentSymbol {
                            name: part.name.to_string(),
                            detail: Some(detail),
                            kind: SymbolKind::EVENT,
                            tags: None,
                            deprecated: None,
                            range: self.span_to_range(span),
                            selection_range: self.span_to_range(span),
                            children: None,
                        };

                        children.push(child);
                    }
                }
                FunctionKind::Raise => {
                    if let Some(span) = part.name.opt_span() {
                        let detail = Type::Function(part.ty.clone()).to_string();

                        #[allow(deprecated)]
                        let child = DocumentSymbol {
                            name: part.name.to_string(),
                            detail: Some(detail),
                            kind: SymbolKind::EVENT,
                            tags: None,
                            deprecated: None,
                            range: self.span_to_range(span),
                            selection_range: self.span_to_range(span),
                            children: None,
                        };

                        children.push(child);
                    }
                }
                FunctionKind::Normal => {
                    if let Some(span) = part.name.opt_span() {
                        let detail = Some(
                            Type::Function(part.ty.clone())
                                .compact_display()
                                .to_string(),
                        );

                        #[allow(deprecated)]
                        let child = DocumentSymbol {
                            name: part.name.to_string(),
                            detail,
                            kind: SymbolKind::METHOD,
                            tags: None,
                            deprecated: None,
                            range: self.span_to_range(span),
                            selection_range: self.span_to_range(span),
                            children: None,
                        };

                        children.push(child);
                    }
                }
                FunctionKind::Runtime => unreachable!(),
            }
        }

        #[allow(deprecated)]
        let symbol = DocumentSymbol {
            name: definition.ty.name.to_string(),
            detail: None,
            kind: SymbolKind::INTERFACE,
            tags: None,
            deprecated: None,
            range: self.span_to_range(name_span),
            selection_range: self.span_to_range(name_span),
            children: if children.is_empty() {
                None
            } else {
                Some(children)
            },
        };

        Some(symbol)
    }
}

#[derive(Debug, Clone)]
struct HoverEntry {
    span: Span,
    label: String,
    doc: Option<String>,
}

impl HoverEntry {
    fn contains(&self, offset: usize) -> bool {
        self.span.start <= offset && offset < self.span.end
    }

    fn len(&self) -> usize {
        self.span.end.saturating_sub(self.span.start)
    }
}

#[derive(Debug, Clone)]
struct DefinitionEntry {
    usage: Span,
    target: Span,
}

const HOVER_WIDTH: usize = 80;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct EnumVariantKey {
    enum_name: String,
    variant_name: String,
}

impl EnumVariantKey {
    fn new(enum_name: &str, variant_name: &str) -> Self {
        Self {
            enum_name: enum_name.to_string(),
            variant_name: variant_name.to_string(),
        }
    }
}

#[derive(Debug, Clone)]
enum EnumVariantPayloadInfo {
    Unit,
    Tuple(Vec<Type>),
    Struct(Vec<(String, Type)>),
}

fn format_enum_variant_hover_from_info(
    enum_name: &str,
    variant_name: &str,
    info: &EnumVariantPayloadInfo,
) -> String {
    match info {
        EnumVariantPayloadInfo::Unit => format!("{enum_name}::{variant_name}"),
        EnumVariantPayloadInfo::Tuple(types) => {
            if types.is_empty() {
                format!("{enum_name}::{variant_name}()")
            } else {
                let payload = types
                    .iter()
                    .map(|ty| ty.compact_display().to_string())
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("{enum_name}::{variant_name}({payload})")
            }
        }
        EnumVariantPayloadInfo::Struct(fields) => {
            let rendered_fields = fields
                .iter()
                .map(|(name, ty)| (name.clone(), ty.compact_display().to_string()))
                .collect::<Vec<_>>();
            format_struct_variant_hover(enum_name, variant_name, &rendered_fields)
        }
    }
}

fn format_struct_variant_hover(
    enum_name: &str,
    variant_name: &str,
    fields: &[(String, String)],
) -> String {
    if fields.is_empty() {
        return format!("{enum_name}::{variant_name} {{}}");
    }

    let inline_body = fields
        .iter()
        .map(|(name, ty)| format!("{name}: {ty}"))
        .collect::<Vec<_>>()
        .join(", ");

    let inline = format!("{enum_name}::{variant_name} {{ {inline_body} }}");

    if fields.len() < 3 && inline.len() <= HOVER_WIDTH {
        return inline;
    }

    let mut out = format!("{enum_name}::{variant_name} {{\n");

    for (name, ty) in fields {
        out.push_str(&format!("    {name}: {ty},\n"));
    }

    out.push('}');

    out
}

fn format_variant_with_params(
    enum_name: &str,
    enum_type: &EnumType,
    variant_name: &str,
    params: &HashMap<TypeVarId, String>,
) -> Option<String> {
    let variant = enum_type.get_variant(variant_name)?;
    Some(match &variant.kind {
        EnumVariantKind::Unit => format!("{enum_name}::{variant_name}"),
        EnumVariantKind::Tuple(types) => {
            if types.is_empty() {
                format!("{enum_name}::{variant_name}()")
            } else {
                let payload = types
                    .iter()
                    .map(|ty| ty.compact_display_with_params(params).to_string())
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("{enum_name}::{variant_name}({payload})")
            }
        }
        EnumVariantKind::Struct(fields) => {
            let rendered: Vec<(String, String)> = fields
                .iter()
                .map(|f| {
                    (
                        f.name.to_string(),
                        f.ty.compact_display_with_params(params).to_string(),
                    )
                })
                .collect();
            format_struct_variant_hover(enum_name, variant_name, &rendered)
        }
    })
}

impl DefinitionEntry {
    fn contains(&self, offset: usize) -> bool {
        self.usage.start <= offset && offset < self.usage.end
    }

    fn len(&self) -> usize {
        self.usage.end.saturating_sub(self.usage.start)
    }
}

#[derive(Debug, Clone)]
struct StructTypeEntry {
    name: String,
    ty: Type,
}

fn offset_to_position_in(rope: &Rope, mut offset: usize) -> Position {
    let total = rope.len_chars();

    if offset > total {
        offset = total;
    }

    let line = rope.char_to_line(offset);

    let line_start = rope.line_to_char(line);

    let column = offset.saturating_sub(line_start);

    Position {
        line: line as u32,
        character: column as u32,
    }
}

/// Span of the name of the top-level definition called `name`, if any.
fn top_level_definition_span(program: &Program, name: &str) -> Option<Span> {
    program.definitions.iter().find_map(|def| {
        let ident = match &def.node {
            untyped_ast::Definition::Function(f) => &f.name,
            untyped_ast::Definition::Struct(s) => &s.name,
            untyped_ast::Definition::Enum(e) => &e.name,
            untyped_ast::Definition::Utxo(u) => &u.name,
            untyped_ast::Definition::Token(t) => &t.name,
            untyped_ast::Definition::Abi(a) => &a.name,
            _ => return None,
        };
        (ident.name == name).then(|| ident.opt_span()).flatten()
    })
}

/// Convert an LSP `Uri` (`file:///abs/path/to/foo.star`) to a `PathBuf`.
/// Returns `None` for non-file URIs (e.g. `untitled:`, `vscode-vfs:`) or if
/// the URI can't be percent-decoded.
pub fn uri_to_file_path(uri: &Uri) -> Option<PathBuf> {
    let s = uri.as_str();
    let raw = s.strip_prefix("file://")?;
    // On Windows VS Code emits `file:///C:/...`; on Unix it's `file:///abs/...`.
    // After stripping `file://`, both look like `/...` (Unix) or `/C:/...` (Win).
    let decoded = percent_decode(raw);
    Some(PathBuf::from(decoded))
}

/// Convert an absolute `/`-separated path to a `file://` URI.
///
/// Unlike `UriExt::from_file_path`, this never touches the filesystem, and
/// works on `wasm32-unknown-unknown` where `Path::is_absolute` is always false.
pub fn file_path_to_uri(path: &Path) -> Option<Uri> {
    let path = path.to_str()?.replace('\\', "/");
    let mut out = String::from("file://");
    if !path.starts_with('/') {
        // Windows drive paths: `C:/...` -> `file:///C:/...`.
        out.push('/');
    }
    for b in path.bytes() {
        if b.is_ascii_alphanumeric() || b"-._~/:".contains(&b) {
            out.push(b as char);
        } else {
            out.push_str(&format!("%{b:02X}"));
        }
    }
    out.parse().ok()
}

/// Minimal percent-decoder. The LSP only sends URIs the editor produced, so
/// we don't need to handle every edge case — only `%20`-style escapes.
fn percent_decode(s: &str) -> String {
    let bytes = s.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'%'
            && i + 2 < bytes.len()
            && let (Some(h), Some(l)) = (hex_digit(bytes[i + 1]), hex_digit(bytes[i + 2]))
        {
            out.push((h << 4) | l);
            i += 3;
            continue;
        }
        out.push(bytes[i]);
        i += 1;
    }
    String::from_utf8_lossy(&out).into_owned()
}

fn hex_digit(b: u8) -> Option<u8> {
    match b {
        b'0'..=b'9' => Some(b - b'0'),
        b'a'..=b'f' => Some(b - b'a' + 10),
        b'A'..=b'F' => Some(b - b'A' + 10),
        _ => None,
    }
}

/// Pick the workspace root for typechecking `file_path`.
///
/// First, look for a `workspace_folders` entry that contains `file_path` —
/// these come from the editor's `initialize` params (LSP
/// `workspaceFolders`). If multiple folders contain the file, the deepest
/// one wins, so nested workspaces still get sensible scoping.
///
/// If no announced folder contains the file (or the editor announced
/// none), fall back to the file's parent directory.
fn workspace_root_for(vfs: &dyn Vfs, file_path: &Path, workspace_folders: &[PathBuf]) -> PathBuf {
    let mut best: Option<&Path> = None;
    for folder in workspace_folders {
        let candidate = vfs.canonicalize(folder).unwrap_or_else(|_| folder.clone());
        if file_path.starts_with(&candidate) {
            // Prefer the deepest containing folder.
            if best.is_none_or(|cur| {
                candidate.as_path().components().count() > cur.components().count()
            }) {
                // Storing as PathBuf via unsafe gymnastics is overkill;
                // re-derive at the end.
                let _ = best.replace(folder.as_path());
            }
        }
    }
    if let Some(found) = best {
        return vfs
            .canonicalize(found)
            .unwrap_or_else(|_| found.to_path_buf());
    }

    file_path
        .parent()
        .map_or_else(|| PathBuf::from("."), Path::to_path_buf)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn public_utxo_method_symbols_hover_and_definition() {
        let uri: Uri = "untitled:public-utxo.star".parse().unwrap();
        let source = r#"utxo Foo {
    main fn new() {
        yield();
    }

    pub fn value() -> i64 {
        42
    }
}

script fn example() -> i64 {
    Foo::new().value()
}
"#;
        let vfs = OverlayFs::new(Default::default(), Arc::new(starstream_types::NativeFs));
        let state = DocumentState::from_text(&uri, source, None, &[], &vfs);
        assert!(state.diagnostics.is_empty(), "{:?}", state.diagnostics);
        let Some(DocumentSymbolResponse::Nested(symbols)) = state.document_symbols() else {
            panic!("expected document symbols");
        };
        let utxo = symbols.iter().find(|symbol| symbol.name == "Foo").unwrap();
        let children = utxo.children.as_ref().unwrap();
        assert_eq!(
            children
                .iter()
                .map(|child| child.name.as_str())
                .collect::<Vec<_>>(),
            ["new", "value"]
        );
        assert!(
            children
                .iter()
                .all(|child| child.kind == SymbolKind::FUNCTION)
        );

        let usage = state.offset_to_position(source.rfind("value()").unwrap());
        assert!(state.hover(usage).is_some());
        let method = children.iter().find(|child| child.name == "value").unwrap();
        let definition = state.goto_definition(&uri, usage).unwrap();
        assert_eq!(definition.uri, uri);
        assert_eq!(definition.range, method.selection_range);
    }

    const LIB: &str = "fn add(a: i64, b: i64) -> i64 {\n    a + b\n}\n";
    const MAIN: &str =
        "import { add } from \"./lib.star\";\n\nfn main() -> i64 {\n    add(1, 2)\n}\n";

    fn main_uri() -> Uri {
        "file:///ws/main.star".parse().unwrap()
    }

    /// Analyse `/ws/main.star` in a workspace holding `files`. Like the
    /// server, the document's current text is in the overlay, and the base
    /// knows nothing, like in the browser.
    fn analyse_main(files: &[(&str, &str)]) -> DocumentState {
        let mut upper = starstream_types::MemoryFs::new();
        for (path, text) in files {
            upper.insert(path, text.as_bytes());
        }
        let main = files
            .iter()
            .find(|(path, _)| *path == "/ws/main.star")
            .map(|(_, text)| *text)
            .unwrap();
        let vfs = OverlayFs::new(upper, Arc::new(starstream_types::MemoryFs::new()));
        DocumentState::from_text(&main_uri(), main, None, &[PathBuf::from("/ws")], &vfs)
    }

    #[test]
    fn path_imports_resolve_in_memory() {
        let state = analyse_main(&[("/ws/lib.star", LIB), ("/ws/main.star", MAIN)]);
        assert!(state.diagnostics.is_empty(), "{:?}", state.diagnostics);
        assert!(state.depends_on(Path::new("/ws/lib.star")));
    }

    #[test]
    fn goto_definition_crosses_files() {
        let state = analyse_main(&[("/ws/lib.star", LIB), ("/ws/main.star", MAIN)]);
        // `add(1, 2)` jumps into lib.star.
        let location = state
            .goto_definition(
                &main_uri(),
                Position {
                    line: 3,
                    character: 5,
                },
            )
            .unwrap();
        assert_eq!(location.uri.as_str(), "file:///ws/lib.star");
        assert_eq!(
            location.range.start,
            Position {
                line: 0,
                character: 3
            }
        );
    }

    #[test]
    fn argument_mismatch_points_into_the_imported_file() {
        let main =
            "import { add } from \"./lib.star\";\n\nfn main() -> i64 {\n    add(true, 2)\n}\n";
        let state = analyse_main(&[("/ws/lib.star", LIB), ("/ws/main.star", main)]);
        assert_eq!(state.diagnostics.len(), 1, "{:?}", state.diagnostics);
        let related = state.diagnostics[0]
            .related_information
            .as_deref()
            .unwrap_or_default();
        assert_eq!(related.len(), 1, "{related:?}");
        assert_eq!(related[0].message, "parameter expects `i64`");
        // The `i64` of `a: i64` in lib.star, not that offset in main.star.
        assert_eq!(related[0].location.uri.as_str(), "file:///ws/lib.star");
        assert_eq!(
            related[0].location.range,
            Range {
                start: Position {
                    line: 0,
                    character: 10
                },
                end: Position {
                    line: 0,
                    character: 13
                },
            }
        );
    }

    #[test]
    fn missing_import_is_reported_on_the_import() {
        let state = analyse_main(&[("/ws/main.star", "import { add } from \"./nope.star\";\n")]);
        assert_eq!(state.diagnostics.len(), 1, "{:?}", state.diagnostics);
        assert!(state.diagnostics[0].message.starts_with("failed to read"));
        assert!(state.diagnostics[0].message.contains("nope.star"));
    }

    #[test]
    fn broken_import_is_reported_on_the_import() {
        let state = analyse_main(&[("/ws/lib.star", "fn add("), ("/ws/main.star", MAIN)]);
        assert_eq!(state.diagnostics.len(), 1, "{:?}", state.diagnostics);
        assert!(state.diagnostics[0].message.contains("has errors"));
        assert_eq!(state.diagnostics[0].range.start.line, 0);
        // Fixing lib.star must re-check main.star.
        assert!(state.depends_on(Path::new("/ws/lib.star")));
    }

    #[test]
    fn unattributable_graph_errors_fall_back_to_single_file() {
        // The cycle is between a and b, not in main, so there's nothing to
        // report on main's import; main is checked on its own instead.
        let state = analyse_main(&[
            (
                "/ws/a.star",
                "import { b } from \"./b.star\";\nfn a() { }\n",
            ),
            (
                "/ws/b.star",
                "import { a } from \"./a.star\";\nfn b() { }\n",
            ),
            (
                "/ws/main.star",
                "import { a } from \"./a.star\";\n\nfn main() -> bool {\n    1\n}\n",
            ),
        ]);
        assert!(
            state
                .diagnostics
                .iter()
                .any(|d| d.severity == Some(DiagnosticSeverity::ERROR)),
            "expected the type error in main to be reported: {:?}",
            state.diagnostics
        );
    }

    #[test]
    fn file_path_to_uri_escapes() {
        assert_eq!(
            file_path_to_uri(Path::new("/a b/c%.star"))
                .unwrap()
                .as_str(),
            "file:///a%20b/c%25.star"
        );
    }
}
