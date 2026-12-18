use std::{
    collections::{BTreeMap, HashMap},
    sync::Arc,
};

use starstream_types::{
    AbiType, DUMMY_SPAN, Identifier, RecordFieldType, Scheme, Span, Type, TypeParam,
    types::EnumVariantKind,
};

use crate::typecheck::{TypeError, TypeErrorKind};

/// The type environment in which a type annotation or expression can be analyzed.
#[derive(Debug)]
pub struct TypeEnv {
    /// The stack of local scopes.
    scopes: Vec<HashMap<String, Binding>>,
    /// Stack of scope depths where active `with` effect handler bodies begin.
    /// Bindings below the top barrier (except `BindingClass::Function`) are
    /// inaccessible inside the handler.
    handler_barriers: Vec<usize>,
    /// The root namespace for global lookups (prelude, imports, and local definitions).
    pub root: Namespace,
    /// Items defined directly in this module, exported to modules that import it.
    pub exports: Namespace,
}

#[derive(Clone, Debug)]
pub struct Binding {
    pub decl_span: Span,
    pub mutable: bool,
    pub scheme: Scheme,
    pub class: BindingClass,
    pub visibility: BindingVisibility,
    /// If this binding carries narrowed ABI handle(s) from `if x is Abi`,
    /// identifies the shared single-call linearity tracker(s).
    pub abi_narrow_ids: Vec<u64>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BindingClass {
    Local,
    Storage,
    Function,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BindingVisibility {
    Private,
    Public,
}

/// Namespace containing names divided into zones.
#[derive(Clone, Default, Debug)]
pub struct Namespace {
    /// Span where this namespace was declared or imported (`None` for built-in/root namespaces).
    pub span: Option<Span>,
    /// Child namespaces.
    pub namespaces: HashMap<String, Namespace>,
    /// Constants in the value zone, namely functions and unit enum variants.
    pub constants: HashMap<String, ConstantInfo>,
    /// Struct constructor zone, including those for struct enum variants.
    pub struct_constructors: HashMap<String, StructConstructor>,
    /// Type zone.
    pub types: HashMap<String, TypeEntry>,
}

#[derive(Clone, Debug)]
pub struct ConstantInfo {
    pub span: Span,
    pub ty: Type,
    pub type_params: Vec<TypeParam>,
    /// If this is a constant of an enum type, which unit variant it is.
    pub variant: usize,
}

#[derive(Clone, Debug)]
pub struct StructConstructor {
    pub span: Span,
    pub ty: Type,
    pub type_params: Vec<TypeParam>,
    pub enum_variant: usize,
}

#[derive(Clone, Debug)]
pub struct TypeEntry {
    pub ty: Type,
    pub span: Span,
    pub type_params: Vec<TypeParam>,
    pub doc: Option<String>,
    pub variant_docs: HashMap<String, String>,
}

impl TypeEnv {
    pub fn new() -> Self {
        Self {
            scopes: vec![HashMap::new()],
            handler_barriers: Vec::new(),
            root: Namespace::default(),
            exports: Namespace::default(),
        }
    }

    pub fn define_constant(&mut self, name: &Identifier, v: ConstantInfo) -> Result<(), TypeError> {
        self.root.insert_constant(name, v.clone())?;
        self.exports.insert_constant(name, v)?;
        Ok(())
    }

    pub fn define_struct_constructor(
        &mut self,
        name: &Identifier,
        v: StructConstructor,
    ) -> Result<(), TypeError> {
        self.root.insert_struct_constructor(name, v.clone())?;
        self.exports.insert_struct_constructor(name, v)?;
        Ok(())
    }

    pub fn define_type(&mut self, name: &Identifier, v: TypeEntry) -> Result<(), TypeError> {
        self.root.insert_type(name, v.clone())?;
        self.exports.insert_type(name, v)?;
        Ok(())
    }

    pub fn define_namespace(&mut self, name: &Identifier, ns: Namespace) -> Result<(), TypeError> {
        self.root.insert_namespace(name, ns.clone())?;
        self.exports.insert_namespace(name, ns)?;
        Ok(())
    }

    pub fn push_scope(&mut self) {
        self.scopes.push(HashMap::new());
    }

    pub fn pop_scope(&mut self) {
        self.scopes.pop();
    }

    pub fn scope_depth(&self) -> usize {
        self.scopes.len()
    }

    pub fn push_handler_scope(&mut self) {
        self.handler_barriers.push(self.scopes.len());
        self.scopes.push(HashMap::new());
    }

    pub fn pop_handler_scope(&mut self) {
        self.scopes.pop();
        self.handler_barriers.pop();
    }

    fn active_barrier(&self) -> usize {
        self.handler_barriers.last().copied().unwrap_or(0)
    }

    pub fn insert(&mut self, name: String, binding: Binding) -> Option<Binding> {
        self.scopes
            .last_mut()
            .expect("type env scope missing")
            .insert(name, binding)
    }

    pub fn get(&self, name: &str) -> Option<&Binding> {
        let barrier = self.active_barrier();
        for scope in self.scopes[barrier..].iter().rev() {
            if let Some(binding) = scope.get(name) {
                return Some(binding);
            }
        }
        // Outside the active effect handler barrier, only function bindings
        // (e.g. enclosing/private helpers) remain callable unless shadowed by
        // an enclosing local or storage variable.
        for scope in self.scopes[..barrier].iter().rev() {
            if let Some(binding) = scope.get(name) {
                return (binding.class == BindingClass::Function).then_some(binding);
            }
        }
        None
    }

    pub fn get_mut(&mut self, name: &str) -> Option<&mut Binding> {
        let barrier = self.active_barrier();
        for scope in self.scopes[barrier..].iter_mut().rev() {
            if let Some(binding) = scope.get_mut(name) {
                return Some(binding);
            }
        }
        None
    }

    /// If inside an effect handler and `name` resolves to a local or storage
    /// binding outside the handler barrier, returns that outer binding.
    pub fn get_captured_outer(&self, name: &str) -> Option<&Binding> {
        let barrier = self.active_barrier();
        if barrier == 0 {
            return None;
        }
        for scope in self.scopes[..barrier].iter().rev() {
            if let Some(binding) = scope.get(name) {
                return (binding.class != BindingClass::Function).then_some(binding);
            }
        }
        None
    }

    /// Iterate all live `BindingClass::Local` bindings declared at or above
    /// `start_depth` (used to verify no handles are live across `yield`).
    pub fn live_locals_since(&self, start_depth: usize) -> Vec<(&str, &Binding)> {
        let mut out = Vec::new();
        for scope in self.scopes.iter().skip(start_depth) {
            for (name, binding) in scope {
                if binding.class == BindingClass::Local {
                    out.push((name.as_str(), binding));
                }
            }
        }
        // Sort deterministically by declaration span start so diagnostics are stable.
        out.sort_by_key(|(_, b)| b.decl_span.start);
        out
    }

    pub fn get_in_current_scope(&self, name: &str) -> Option<&Binding> {
        self.scopes.last().and_then(|scope| scope.get(name))
    }

    /// Collect a snapshot of the current bindings, with inner scopes shadowing
    /// outer ones, returned as a sorted map for deterministic formatting.
    pub fn snapshot(&self) -> BTreeMap<String, Scheme> {
        let barrier = self.active_barrier();
        let mut map = BTreeMap::new();
        for scope in &self.scopes[..barrier] {
            for (name, binding) in scope {
                if binding.class == BindingClass::Function {
                    map.insert(name.clone(), binding.scheme.clone());
                }
            }
        }
        for scope in &self.scopes[barrier..] {
            for (name, binding) in scope {
                map.insert(name.clone(), binding.scheme.clone());
            }
        }
        map
    }
}

impl Default for TypeEnv {
    fn default() -> Self {
        Self::new()
    }
}

impl ConstantInfo {
    pub fn new(span: Span, ty: Type) -> ConstantInfo {
        ConstantInfo {
            span,
            ty,
            type_params: vec![],
            variant: 0,
        }
    }
}

impl StructConstructor {
    pub fn fields(&self) -> &[RecordFieldType] {
        match &self.ty {
            Type::Record(r) => &r.fields,
            Type::Enum(enum_) => match &enum_.variants[self.enum_variant].kind {
                EnumVariantKind::Struct(r) => r,
                _ => unreachable!(),
            },
            _ => unreachable!(),
        }
    }
}

impl From<Type> for TypeEntry {
    fn from(value: Type) -> Self {
        TypeEntry {
            ty: value,
            span: DUMMY_SPAN,
            type_params: vec![],
            doc: None,
            variant_docs: Default::default(),
        }
    }
}

impl Namespace {
    pub fn add_child(&mut self, name: String) -> &mut Namespace {
        self.namespaces.entry(name).or_default()
    }

    pub fn insert_constant(&mut self, name: &Identifier, v: ConstantInfo) -> Result<(), TypeError> {
        if let Some(old) = self.constants.insert(name.to_string(), v) {
            return Err(collision2(name.as_str(), name.span, old.span));
        }
        Ok(())
    }

    pub fn insert_struct_constructor(
        &mut self,
        name: &Identifier,
        v: StructConstructor,
    ) -> Result<(), TypeError> {
        if let Some(old) = self.struct_constructors.insert(name.to_string(), v) {
            return Err(collision(name.as_str(), name.span, old.span));
        }
        Ok(())
    }

    pub fn insert_type(&mut self, name: &Identifier, v: TypeEntry) -> Result<(), TypeError> {
        if let Some(old) = self.types.insert(name.to_string(), v) {
            return Err(collision(name.as_str(), name.span, old.span));
        }
        Ok(())
    }

    pub fn insert_namespace(
        &mut self,
        name: &Identifier,
        mut ns: Namespace,
    ) -> Result<(), TypeError> {
        if let Some(old) = self.namespaces.get(name.as_str()) {
            return Err(namespace_collision(name.as_str(), name.span, old.span));
        }
        ns.span = name.opt_span();
        self.namespaces.insert(name.to_string(), ns);
        Ok(())
    }

    /// Import like `import ns from ...`
    pub fn import_as_namespace(
        &mut self,
        name: &Identifier,
        other: &Namespace,
    ) -> Result<(), TypeError> {
        self.insert_namespace(name, other.clone())
    }

    /// Import like `import { their_name as name } from ...`
    pub fn import_name_from(
        &mut self,
        name: &Identifier,
        other: &Namespace,
        their_name: &str,
        source: &str,
    ) -> Result<(), TypeError> {
        let mut ok = false;
        if let Some(v) = other.types.get(their_name) {
            self.insert_type(name, v.clone())?;
            ok = true;
        }
        if let Some(v) = other.struct_constructors.get(their_name) {
            self.insert_struct_constructor(name, v.clone())?;
            ok = true;
        }
        if let Some(v) = other.constants.get(their_name) {
            self.insert_constant(name, v.clone())?;
            ok = true;
        }
        if let Some(child) = other.namespaces.get(their_name) {
            self.import_as_namespace(name, child)?;
            ok = true;
        }
        if ok {
            Ok(())
        } else {
            Err(TypeError::new(
                TypeErrorKind::UnknownImportFunction {
                    path: source.to_string(),
                    name: their_name.to_string(),
                },
                name.span,
            ))
        }
    }

    /// Import like `import * from ...`
    pub fn import_all_from(&mut self, other: &Namespace) -> Result<(), TypeError> {
        for (k, v) in &other.namespaces {
            if let Some(old) = self.namespaces.get(k) {
                return Err(namespace_collision(
                    k,
                    v.span.unwrap_or(DUMMY_SPAN),
                    old.span,
                ));
            }
            self.namespaces.insert(k.to_owned(), v.clone());
        }
        for (k, v) in &other.constants {
            if let Some(old) = self.constants.insert(k.to_owned(), v.clone()) {
                return Err(collision2(k, v.span, old.span));
            }
        }
        for (k, v) in &other.struct_constructors {
            if let Some(old) = self.struct_constructors.insert(k.to_owned(), v.clone()) {
                return Err(collision(k, v.span, old.span));
            }
        }
        for (k, v) in &other.types {
            if let Some(old) = self.types.insert(k.to_owned(), v.clone()) {
                return Err(collision(k, v.span, old.span));
            }
        }
        Ok(())
    }

    pub fn get_child(&self, path: &[Identifier]) -> Result<&Namespace, TypeError> {
        let mut ns = self;
        for each in path {
            match ns.namespaces.get(each.as_str()) {
                Some(next) => ns = next,
                None => {
                    return Err(TypeError::new(
                        TypeErrorKind::UnknownNamespace {
                            name: each.to_string(),
                        },
                        each.span,
                    ));
                }
            }
        }
        Ok(ns)
    }

    pub fn get_abi(&self, name: &Identifier) -> Result<&Arc<AbiType>, TypeError> {
        if let Some(type_entry) = self.types.get(name.as_str())
            && let Type::Abi(abi) = &type_entry.ty
        {
            return Ok(abi);
        }
        Err(TypeError::new(
            TypeErrorKind::UnknownAbi {
                name: name.to_string(),
            },
            name.span(),
        ))
    }
}

fn collision(name: &str, span: Span, prev: Span) -> TypeError {
    TypeError::new(
        TypeErrorKind::TypeAlreadyDefined {
            name: name.to_string(),
        },
        span,
    )
    .with_secondary(prev, "previously defined here")
}

fn collision2(name: &str, span: Span, prev: Span) -> TypeError {
    TypeError::new(
        TypeErrorKind::FunctionAlreadyDefined {
            name: name.to_string(),
        },
        span,
    )
    .with_secondary(prev, "previously defined here")
}

fn namespace_collision(name: &str, span: Span, prev: Option<Span>) -> TypeError {
    let err = TypeError::new(
        TypeErrorKind::NamespaceAlreadyDefined {
            name: name.to_string(),
        },
        span,
    );
    match prev {
        Some(prev) => err.with_secondary(prev, "previously defined here"),
        None => err.with_help(format!("`{name}` is a built-in namespace from the prelude")),
    }
}
