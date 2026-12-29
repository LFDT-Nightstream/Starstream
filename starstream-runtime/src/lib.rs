use core::iter;
use core::ops::Deref;
use core::pin::Pin;
use core::sync::atomic::{AtomicBool, Ordering};

use std::collections::HashSet;
use std::sync::{Arc, OnceLock};

use sha2::Digest;
use tracing::{debug, instrument, warn};
use wasmtime::component::{
    Component, ComponentExportIndex, ExportLookup, Func, HasSelf, Instance, InstancePre, Linker,
    LinkerInstance, Resource, ResourceAny, ResourceTable, ResourceType, Type, Val, types,
};
use wasmtime::error::Context as _;
use wasmtime::{AsContextMut, Engine, StoreContextMut, bail, ensure, format_err};

pub mod bindings {
    // NOTE: `starstream:std/{builtin,utxo-context}` bindings are hand-written
    wasmtime::component::bindgen!({
        path: "../starstream-to-wasm/wit",
        inline: "
            package starstream:host;

            world host {
                import starstream:std/cardano;
                import starstream:std/ledger;
            }
        ",
        imports: {
            default: tracing | trappable,
        }
    });
}

pub fn configure_wasmtime(engine_config: &mut wasmtime::Config) -> &mut wasmtime::Config {
    engine_config
        .cranelift_nan_canonicalization(true)
        .guest_debug(true)
        .relaxed_simd_deterministic(true)
        .shared_memory(false)
        .wasm_component_model_implements(true)
        .wasm_features(wasmtime::WasmFeatures::THREADS, false)
}

#[derive(Clone, Debug)]
pub struct UtxoImport<'a> {
    pub name: &'a str,
    pub external_id: &'a str,
    pub ty: types::ComponentInstance,
}

/// Iterate over UTXOs imported by this [Contract].
#[instrument(level = "trace", skip_all)]
pub fn utxo_imports<'a>(
    engine: &'a Engine,
    ty: &'a types::Component,
) -> impl Iterator<Item = wasmtime::Result<UtxoImport<'a>>> {
    ty.imports(engine).filter_map(
        |(
            name,
            types::ComponentExtern {
                ty, external_id, ..
            },
        )| {
            let types::ComponentItem::ComponentInstance(ty) = ty else {
                return None;
            };
            let ("starstream:utxo", name) = name.split_once('/')? else {
                return None;
            };
            if let Some(external_id) = external_id {
                Some(Ok(UtxoImport {
                    name,
                    external_id,
                    ty,
                }))
            } else {
                Some(Err(format_err!(
                    "`external-id` missing for UTXO import `{name}`"
                )))
            }
        },
    )
}

#[derive(Clone, Debug)]
pub struct TokenImport<'a> {
    pub name: &'a str,
    pub external_id: &'a str,
    pub ty: types::ComponentInstance,
}

/// Iterate over tokens imported by this [Contract].
#[instrument(level = "trace", skip_all)]
pub fn token_imports<'a>(
    engine: &'a Engine,
    ty: &'a types::Component,
) -> impl Iterator<Item = wasmtime::Result<TokenImport<'a>>> {
    ty.imports(engine).filter_map(
        |(
            name,
            types::ComponentExtern {
                ty, external_id, ..
            },
        )| {
            let types::ComponentItem::ComponentInstance(ty) = ty else {
                return None;
            };
            let ("starstream:token", name) = name.split_once('/')? else {
                return None;
            };
            if let Some(external_id) = external_id {
                Some(Ok(TokenImport {
                    name,
                    external_id,
                    ty,
                }))
            } else {
                Some(Err(format_err!(
                    "`external-id` missing for token import `{name}`"
                )))
            }
        },
    )
}

#[derive(Clone, Debug)]
pub struct CoordinationScriptImport<'a> {
    pub name: &'a str,
    pub external_id: &'a str,
    pub ty: types::ComponentFunc,
}

pub struct CoordinationScriptInstanceImport<'a> {
    engine: &'a Engine,
    ty: types::ComponentInstance,
}

impl<'a> CoordinationScriptInstanceImport<'a> {
    /// Iterate over coordination scripts exported by this [ContractInstanceImport].
    pub fn coordination_scripts<'b: 'a>(
        &'b self,
    ) -> impl Iterator<Item = wasmtime::Result<CoordinationScriptImport<'b>>> {
        self.ty.exports(self.engine).filter_map(
            |(
                name,
                types::ComponentExtern {
                    ty, external_id, ..
                },
            )| {
                let types::ComponentItem::ComponentFunc(ty) = ty else {
                    return None;
                };
                if let Some(external_id) = external_id {
                    Some(Ok(CoordinationScriptImport {
                        name,
                        external_id,
                        ty,
                    }))
                } else {
                    Some(Err(format_err!(
                        "`external-id` missing for coordination script import `{name}`"
                    )))
                }
            },
        )
    }
}

/// Lookup a `starstream:contract` instance import.
#[instrument(level = "trace", skip_all)]
pub fn get_coordination_script_instance_import<'a>(
    engine: &'a Engine,
    ty: &types::Component,
) -> Option<CoordinationScriptInstanceImport<'a>> {
    let types::ComponentExtern { ty, .. } = ty.get_import(engine, "starstream:contract/scripts")?;
    let types::ComponentItem::ComponentInstance(ty) = ty else {
        return None;
    };
    Some(CoordinationScriptInstanceImport { engine, ty })
}

pub trait ContractLookup<T> {
    /// Lookup a contract by `external_id`
    fn get_contract(&self, external_id: &str) -> wasmtime::Result<Contract<T>>;
}

impl<T> ContractLookup<T> for &dyn ContractLookup<T> {
    fn get_contract(&self, external_id: &str) -> wasmtime::Result<Contract<T>> {
        (**self).get_contract(external_id)
    }
}

/// Runtime-internal data structures which all implementors of `Host` must include.
#[derive(Default, Debug)]
pub struct StarstreamCtx {
    pub instance_stack: Vec<InstanceStackFrame>,
    pub effect_stack: Vec<EffectStackFrame>,
    in_token_hook: bool,
}

#[derive(Debug)]
pub struct InstanceStackFrame {
    pub instance: ContractInstance,
    pub kind: CallKind,
}

#[derive(Debug, PartialEq, Eq)]
pub enum CallKind {
    CoordinationScript,
    UtxoMethod,
    TokenMethod,
    EffectHandler,
    Storage,
}

#[derive(Debug, Clone)]
pub struct EffectStackFrame {
    pub instance: ContractInstance,
    pub id: u32,
    pub effects_handled: HashSet<[u64; 4]>,
}

pub trait Host:
    bindings::starstream::std::cardano::Host
    + bindings::starstream::std::ledger::Host
    + Send
    + Sized
    + 'static
{
    type UtxoContext: Clone + Send;

    fn table(&mut self) -> &mut ResourceTable;

    fn starstream(&mut self) -> &mut StarstreamCtx;

    fn call_utxo_main<'a>(
        store: StoreContextMut<'a, Self>,
        export: UtxoExport,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            UtxoContext<Self::UtxoContext>,
        ) -> Pin<
            Box<dyn Future<Output = wasmtime::Result<Utxo<Self::UtxoContext>>> + Send + 'b>,
        > + Send,
    ) -> impl Future<Output = wasmtime::Result<Utxo<Self::UtxoContext>>> + Send;

    fn has_method(
        store: StoreContextMut<Self>,
        cx: Resource<Utxo<Self::UtxoContext>>,
        hash: (u64, u64, u64, u64),
    ) -> wasmtime::Result<bool>;

    fn drop_utxo(
        store: StoreContextMut<Self>,
        cx: Resource<Utxo<Self::UtxoContext>>,
    ) -> wasmtime::Result<()>;

    fn implements_method(
        store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
        hash: (u64, u64, u64, u64),
    ) -> wasmtime::Result<()>;

    fn resume(
        store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
    ) -> wasmtime::Result<()>;

    fn drop_utxo_context(
        store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
    ) -> wasmtime::Result<()>;

    fn drop_token(store: StoreContextMut<Self>, cx: Resource<Token>) -> wasmtime::Result<()>;

    /// Mint a token by calling `f`, which calls the token contract's `mint fn`.
    ///
    /// A host rejecting the token returned by `f` must drop it.
    fn mint_token<'a>(
        mut store: StoreContextMut<'a, Self>,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
        )
            -> Pin<Box<dyn Future<Output = wasmtime::Result<Token>> + Send + 'b>>
        + Send,
    ) -> impl Future<Output = wasmtime::Result<Token>> + Send {
        async move { f(&mut store).await }
    }

    /// Burn `token` by passing it to `f`, which calls the token contract's `burn fn`.
    ///
    /// If the host rejects the burn without calling `f`, the token stays in the table.
    fn burn_token<'a>(
        mut store: StoreContextMut<'a, Self>,
        token: Resource<Token>,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            Resource<Token>,
        )
            -> Pin<Box<dyn Future<Output = wasmtime::Result<()>> + Send + 'b>>
        + Send,
    ) -> impl Future<Output = wasmtime::Result<()>> + Send {
        async move { f(&mut store, token).await }
    }

    /// Attach `token` to `utxo` by passing them to `f`, which calls the token contract's `attach`
    /// method and adds `token` to the tokens attached to `utxo`. Read `token` before calling `f`,
    /// which removes it from the resource table.
    fn attach_token<'a>(
        mut store: StoreContextMut<'a, Self>,
        token: Resource<Token>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            Resource<Token>,
            Resource<Utxo<Self::UtxoContext>>,
        )
            -> Pin<Box<dyn Future<Output = wasmtime::Result<()>> + Send + 'b>>
        + Send,
    ) -> impl Future<Output = wasmtime::Result<()>> + Send {
        async move { f(&mut store, token, utxo).await }
    }

    /// Detach the token of the requested type most recently attached to `utxo`, if any, by passing
    /// `utxo` to `f`, which removes the token from the tokens attached to `utxo` and calls the
    /// token contract's `detach` method.
    ///
    /// The requested type is the token instance `instance_name` exported by the contract
    /// `external_id`, see [`Token::external_id`] and [`Token::instance_name`].
    fn detach_token<'a>(
        mut store: StoreContextMut<'a, Self>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
        external_id: &Arc<str>,
        instance_name: &Arc<str>,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            Resource<Utxo<Self::UtxoContext>>,
        ) -> Pin<
            Box<dyn Future<Output = wasmtime::Result<Option<Resource<Token>>>> + Send + 'b>,
        > + Send,
    ) -> impl Future<Output = wasmtime::Result<Option<Resource<Token>>>> + Send {
        _ = (external_id, instance_name);
        async move { f(&mut store, utxo).await }
    }

    fn emit_event(
        store: StoreContextMut<Self>,
        abi_name: &Arc<str>,
        name: &Arc<str>,
        ty: types::ComponentFunc,
        params: &[Val],
    ) -> wasmtime::Result<()>;
}

enum ContractImportTarget<'a, T: 'static> {
    This {
        contract: &'a Arc<OnceLock<Contract<T>>>,
        component: &'a Component,
        external_id: &'a Arc<str>,
    },
    External(Contract<T>),
}

impl<T> ContractImportTarget<'_, T> {
    fn component(&self) -> &Component {
        match self {
            Self::This { component, .. } => component,
            Self::External(contract) => contract.pre.component(),
        }
    }

    fn external_id(&self) -> &Arc<str> {
        match self {
            Self::This { external_id, .. } => external_id,
            Self::External(contract) => &contract.external_id,
        }
    }
}

enum ImportedContract<T: 'static> {
    This(Arc<OnceLock<Contract<T>>>),
    External(Contract<T>),
}

impl<T: 'static> Clone for ImportedContract<T> {
    fn clone(&self) -> Self {
        match self {
            Self::This(contract) => Self::This(Arc::clone(contract)),
            Self::External(contract) => Self::External(contract.clone()),
        }
    }
}

impl<T: 'static> From<&ContractImportTarget<'_, T>> for ImportedContract<T> {
    fn from(target: &ContractImportTarget<'_, T>) -> Self {
        match target {
            ContractImportTarget::This { contract, .. } => Self::This(Arc::clone(contract)),
            ContractImportTarget::External(contract) => Self::External(contract.clone()),
        }
    }
}

impl<T: 'static> ImportedContract<T> {
    fn as_contract(&self) -> Option<&Contract<T>> {
        match self {
            Self::This(contract) => contract.get(),
            Self::External(contract) => Some(contract),
        }
    }
}

#[instrument(level = "trace", skip_all, ret)]
fn get_func(
    store: impl AsContextMut<Data: Send>,
    instance: &Instance,
    name: impl ExportLookup,
) -> wasmtime::Result<Func> {
    instance
        .get_func(store, name)
        .context("function export not found")
}

#[instrument(level = "trace", skip_all, ret)]
async fn call_func<T: Host>(
    mut store: impl AsContextMut<Data = T>,
    instance: &ContractInstance,
    kind: CallKind,
    name: impl ExportLookup,
    params: impl AsRef<[Val]>,
    mut results: impl AsMut<[Val]>,
) -> wasmtime::Result<()> {
    // A callback can run on a suspended instance, but cannot start another
    // UTXO method on it. Keep the guard across host calls and suspension.
    let _invocation = if kind == CallKind::UtxoMethod {
        Some(UtxoInvocation::enter(&instance.utxo_active)?)
    } else {
        None
    };
    let f = get_func(store.as_context_mut(), &instance.instance, name)?;
    let effect_stack_len = store
        .as_context_mut()
        .data_mut()
        .starstream()
        .effect_stack
        .len();

    store
        .as_context_mut()
        .data_mut()
        .starstream()
        .instance_stack
        .push(InstanceStackFrame {
            instance: instance.clone(),
            kind,
        });
    let result = f
        .call_async(&mut store, params.as_ref(), results.as_mut())
        .await
        .context("failed to call function");
    store
        .as_context_mut()
        .data_mut()
        .starstream()
        .instance_stack
        .pop();
    let mut store = store.as_context_mut();
    let effect_stack = &mut store.data_mut().starstream().effect_stack;
    let new_effect_stack_len = effect_stack.len();
    effect_stack.truncate(effect_stack_len);
    result?;

    if effect_stack_len != new_effect_stack_len {
        bail!(
            "unbalanced effect stack push/pop (before: {effect_stack_len}, after: {new_effect_stack_len})"
        )
    }

    Ok(())
}

/// Whether a value of this type is or holds a value of a type that `f` matches.
fn holds(ty: &Type, f: &dyn Fn(&Type) -> bool) -> bool {
    if f(ty) {
        return true;
    }
    match ty {
        Type::List(ty) => holds(&ty.ty(), f),
        Type::FixedLengthList(ty) => holds(&ty.ty(), f),
        Type::Map(ty) => holds(&ty.key(), f) || holds(&ty.value(), f),
        Type::Record(ty) => ty.fields().any(|field| holds(&field.ty, f)),
        Type::Tuple(ty) => ty.types().any(|ty| holds(&ty, f)),
        Type::Variant(ty) => ty
            .cases()
            .filter_map(|case| case.ty)
            .any(|ty| holds(&ty, f)),
        Type::Option(ty) => holds(&ty.ty(), f),
        Type::Result(ty) => ty.ok().into_iter().chain(ty.err()).any(|ty| holds(&ty, f)),
        Type::Future(ty) => ty.ty().is_some_and(|ty| holds(&ty, f)),
        Type::Stream(ty) => ty.ty().is_some_and(|ty| holds(&ty, f)),
        Type::Own(..)
        | Type::Borrow(..)
        | Type::Bool
        | Type::S8
        | Type::U8
        | Type::S16
        | Type::U16
        | Type::S32
        | Type::U32
        | Type::S64
        | Type::U64
        | Type::Float32
        | Type::Float64
        | Type::Char
        | Type::String
        | Type::Enum(..)
        | Type::Flags(..)
        | Type::ErrorContext => false,
    }
}

/// Whether a value of this type is or holds a resource handle.
fn has_handle(ty: &Type) -> bool {
    holds(ty, &|ty| matches!(ty, Type::Own(..) | Type::Borrow(..)))
}

/// Fails if a typed token function both takes and returns an owned token of type `token_ty`.
fn ensure_mint_or_burn(ty: &types::ComponentFunc, token_ty: ResourceType) -> wasmtime::Result<()> {
    let is_token = |ty: &Type| *ty == Type::Own(token_ty);
    if ty.params().any(|(.., ty)| holds(&ty, &is_token))
        && ty.results().any(|ty| holds(&ty, &is_token))
    {
        bail!("typed token function must not both take and return an owned token");
    }
    Ok(())
}

/// Link ABI event [`types::ComponentFunc`] in a [`LinkerInstance`]
#[instrument(level = "trace", skip_all)]
fn link_event_function<T: Host>(
    linker: &mut LinkerInstance<T>,
    ty: types::ComponentFunc,
    abi_name: &str,
    name: &str,
) -> wasmtime::Result<()> {
    if let Some((param, ..)) = ty.params().find(|(.., ty)| has_handle(ty)) {
        bail!(
            "event `{abi_name}#{name}` takes a handle in parameter `{param}`, events cannot carry handles"
        )
    }
    let abi_name = Arc::<str>::from(abi_name);
    let name = Arc::<str>::from(name);
    ensure!(ty.results().len() == 0);
    linker.func_new(&Arc::clone(&name), move |store, ty, params, _results| {
        T::emit_event(store, &abi_name, &name, ty, params)
    })
}

/// Link dynamic ABI event instance in a [`LinkerInstance`].
#[instrument(level = "trace", skip_all)]
fn link_event_instance<T: Host>(
    engine: &Engine,
    linker: &mut LinkerInstance<T>,
    ty: &types::ComponentInstance,
    abi_name: &str,
) -> wasmtime::Result<()> {
    for (name, types::ComponentExtern { ty, .. }) in ty.exports(engine) {
        debug!(name, "linking event instance item");
        match ty {
            types::ComponentItem::ComponentFunc(ty) => {
                link_event_function(linker, ty, abi_name, name)?;
            }
            types::ComponentItem::CoreFunc(..) => {
                bail!("event instance core function imports unsupported")
            }
            types::ComponentItem::Module(..) => bail!("event instance module imports unsupported"),
            types::ComponentItem::Component(..) => {
                bail!("event instance component imports unsupported")
            }
            types::ComponentItem::ComponentInstance(..) => {
                bail!("event instance component instance imports unsupported")
            }
            types::ComponentItem::Type(..) | types::ComponentItem::Resource(..) => {}
        }
    }
    Ok(())
}

/// Whether a value holds a borrowed resource handle.
fn has_borrows(val: &Val) -> bool {
    match val {
        Val::Resource(resource) => !resource.owned(),
        Val::List(vals) | Val::Tuple(vals) | Val::FixedLengthList(vals) => {
            vals.iter().any(has_borrows)
        }
        Val::Map(entries) => entries
            .iter()
            .any(|(key, value)| has_borrows(key) || has_borrows(value)),
        Val::Record(fields) => fields.iter().any(|(.., val)| has_borrows(val)),
        Val::Variant(.., Some(val))
        | Val::Option(Some(val))
        | Val::Result(Ok(Some(val)) | Err(Some(val))) => has_borrows(val),
        Val::Variant(.., None)
        | Val::Option(None)
        | Val::Result(Ok(None) | Err(None))
        | Val::Bool(..)
        | Val::S8(..)
        | Val::U8(..)
        | Val::S16(..)
        | Val::U16(..)
        | Val::S32(..)
        | Val::U32(..)
        | Val::S64(..)
        | Val::U64(..)
        | Val::Float32(..)
        | Val::Float64(..)
        | Val::Char(..)
        | Val::String(..)
        | Val::Enum(..)
        | Val::Flags(..)
        | Val::Future(..)
        | Val::Stream(..)
        | Val::ErrorContext(..) => false,
    }
}

/// Fails if a parameter of function `name` holds a borrowed handle, other than a `[method]` receiver.
fn ensure_owned(name: &str, ty: &types::ComponentFunc, params: &[Val]) -> wasmtime::Result<()> {
    let mut params = ty.params().zip(params);
    if name.starts_with("[method]") {
        params.next();
    }
    for ((param, ..), val) in params {
        if has_borrows(val) {
            bail!(
                "`{name}` was passed a borrowed handle in parameter `{param}`, handles must be owned"
            )
        }
    }
    Ok(())
}

/// Link ABI effect [`types::ComponentFunc`] in a [`LinkerInstance`]
#[instrument(level = "trace", skip_all)]
fn link_effect_function<T: Host>(
    linker: &mut LinkerInstance<T>,
    _ty: types::ComponentFunc,
    abi_name: &str,
    name: &str,
) -> wasmtime::Result<()> {
    let abi_name = Arc::<str>::from(abi_name);
    let name = Arc::<str>::from(name);
    linker.func_new_async(
        &Arc::clone(&name),
        move |mut store, ty, params, results| {
            let identity = format!("{abi_name}#{name}");
            let digest = sha2::Sha256::digest(&identity);
            let hash = [
                u64::from_le_bytes(<[u8; 8]>::try_from(&digest[0..8]).unwrap()),
                u64::from_le_bytes(<[u8; 8]>::try_from(&digest[8..16]).unwrap()),
                u64::from_le_bytes(<[u8; 8]>::try_from(&digest[16..24]).unwrap()),
                u64::from_le_bytes(<[u8; 8]>::try_from(&digest[24..32]).unwrap()),
            ];

            let abi_name = Arc::clone(&abi_name);
            let name = Arc::clone(&name);
            Box::new(async move {
                ensure_owned(&identity, &ty, params)?;
                let stack = store.as_context_mut().data_mut().starstream().effect_stack.clone();
                debug!(abi = ?abi_name, effect = ?name, ?params, stack_len = ?stack.len(), hash = ?hash, "raise_effect");
                let Some((i, &EffectStackFrame { ref instance, id, .. })) = stack.iter().enumerate().rfind(|(.., frame)| frame.effects_handled.contains(&hash)) else {
                    bail!("effect not handled: {abi_name}::{name}{params:?}")
                };
                let Some(interface) = instance.instance.get_export_index(store.as_context_mut(), None, &format!("starstream:effect-handler/{abi_name}")) else {
                    bail!("instance has no export for declared effect handler (missing interface)");
                };
                let Some(idx) = instance.instance.get_export_index(store.as_context_mut(), Some(&interface), &name) else {
                    bail!("instance has no export for declared effect handler (missing handler)");
                };

                debug!(frame = ?i, ?id, handler = ?idx);

                // Truncate stack, call handler, then restore stack.
                store.as_context_mut().data_mut().starstream().effect_stack = stack[..i].to_vec();
                let mut params_with_id = vec![Val::U32(id)];
                params_with_id.extend_from_slice(params);
                // Use call_func to also push the handler to the `instance_stack` in case of `try` within `with`.
                let call_result = call_func(store.as_context_mut(), &instance, CallKind::EffectHandler, idx, &params_with_id, results).await;
                store.as_context_mut().data_mut().starstream().effect_stack = stack.to_vec();
                call_result
            })
        }
    )
}

/// Link dynamic ABI effect instance in a [`LinkerInstance`].
#[instrument(level = "trace", skip_all)]
fn link_effect_instance<T: Host>(
    engine: &Engine,
    linker: &mut LinkerInstance<T>,
    ty: &types::ComponentInstance,
    abi_name: &str,
) -> wasmtime::Result<()> {
    for (name, types::ComponentExtern { ty, .. }) in ty.exports(engine) {
        debug!(name, "linking effect instance item");
        match ty {
            // Effects look like functions.
            types::ComponentItem::ComponentFunc(ty) => {
                link_effect_function(linker, ty, abi_name, name)?;
            }
            // Types and resources may show up here if they're imported to use as function parameters or returns.
            types::ComponentItem::Type(..) => {}
            types::ComponentItem::Resource(..) => {}
            // Everything else is unsupported.
            types::ComponentItem::CoreFunc(..) => {
                bail!("effect instance core function imports unsupported")
            }
            types::ComponentItem::Module(..) => bail!("effect instance module imports unsupported"),
            types::ComponentItem::Component(..) => {
                bail!("effect instance component imports unsupported")
            }
            types::ComponentItem::ComponentInstance(..) => {
                bail!("effect instance component instance imports unsupported")
            }
        }
    }
    Ok(())
}

/// Link UTXO type test.
#[instrument(level = "trace", skip_all)]
fn link_utxo_is<T: Host>(
    target: &ContractImportTarget<'_, T>,
    linker: &mut LinkerInstance<T>,
    instance_name: &Arc<str>,
) -> wasmtime::Result<()> {
    let external_id = Arc::clone(target.external_id());
    let instance_name = Arc::clone(instance_name);
    linker.func_wrap(
        "is",
        move |mut store, (utxo,): (Resource<Utxo<T::UtxoContext>>,)| {
            let entry = store.data_mut().table().get(&utxo)?;
            Ok((entry.external_id == external_id && entry.instance_name == instance_name,))
        },
    )
}

/// Link UTXO downcast, which traps if the UTXO has another type.
///
/// The result is a new handle to the borrowed UTXO.
#[instrument(level = "trace", skip_all)]
fn link_utxo_downcast<T: Host>(
    target: &ContractImportTarget<'_, T>,
    linker: &mut LinkerInstance<T>,
    instance_name: &Arc<str>,
) -> wasmtime::Result<()> {
    let external_id = Arc::clone(target.external_id());
    let instance_name = Arc::clone(instance_name);
    linker.func_wrap("downcast", move |mut store, (utxo,)| {
        ensure!(
            !Resource::<Utxo<T::UtxoContext>>::owned(&utxo),
            "a UTXO cast borrows its operand"
        );
        let utxo = store
            .data_mut()
            .table()
            .get::<Utxo<T::UtxoContext>>(&utxo)?;
        if utxo.external_id != external_id || utxo.instance_name != instance_name {
            bail!("cannot downcast a UTXO of another type");
        }
        let utxo = utxo.clone();
        let utxo = store.data_mut().table().push(utxo)?;
        Ok((utxo,))
    })
}

/// Link UTXO upcast.
///
/// The result is a new handle to the borrowed UTXO.
#[instrument(level = "trace", skip_all)]
fn link_utxo_upcast<T: Host>(linker: &mut LinkerInstance<T>) -> wasmtime::Result<()> {
    linker.func_wrap("upcast", move |mut store, (utxo,)| {
        ensure!(
            !Resource::<Utxo<T::UtxoContext>>::owned(&utxo),
            "a UTXO cast borrows its operand"
        );
        let utxo = store
            .data_mut()
            .table()
            .get::<Utxo<T::UtxoContext>>(&utxo)
            .cloned()?;
        let utxo = store.data_mut().table().push(utxo)?;
        Ok((utxo,))
    })
}

/// Link typed UTXO main in a [`LinkerInstance`]
#[instrument(level = "trace", skip_all)]
fn link_typed_utxo_main<T: Host>(
    target: &ContractImportTarget<'_, T>,
    linker: &mut LinkerInstance<T>,
    ty: types::ComponentFunc,
    instance_idx: ComponentExportIndex,
    instance_name: &Arc<str>,
    idx: ComponentExportIndex,
    name: &str,
) -> wasmtime::Result<()> {
    let mut results = ty.results();
    let (Some(Type::Own(..)), None) = (results.next(), results.next()) else {
        bail!("`main fn` import does not return a single resource value")
    };
    let contract = ImportedContract::from(target);
    let instance_name = instance_name.clone();
    let export_name = Arc::<str>::from(name);
    linker.func_new_async(name, move |mut store, ty, params, results| {
        let contract = contract.clone();
        let instance_name = instance_name.clone();
        let export_name = Arc::clone(&export_name);
        Box::new(async move {
            ensure_owned(&export_name, &ty, params)?;
            let contract = contract
                .as_contract()
                .context("contract was not initialized")?;
            let export = contract.get_utxo(&instance_name)?;

            let mut params = {
                let mut ps = Vec::with_capacity(params.len().saturating_add(1));
                ps.push(Val::Bool(false));
                ps.extend_from_slice(params);
                ps
            };
            let utxo = T::call_utxo_main(store.as_context_mut(), export, move |store, cx| {
                Box::pin(async move {
                    let instance = contract.instantiate(&mut *store).await?;
                    let cx_res = store.data_mut().table().push(cx.clone())?;
                    let cx_res = cx_res.try_into_resource_any(&mut *store)?;
                    params[0] = Val::Resource(cx_res);
                    instance
                        .construct_utxo(store, instance_idx, instance_name, idx, params, cx)
                        .await
                })
            })
            .await?;
            let utxo = store.data_mut().table().push(utxo)?;
            let utxo = utxo.try_into_resource_any(store.as_context_mut())?;
            results[0] = Val::Resource(utxo);
            Ok(())
        })
    })
}

/// Link typed UTXO method in a [`LinkerInstance`]
#[instrument(level = "trace", skip_all)]
fn link_typed_utxo_method<T: Host>(
    linker: &mut LinkerInstance<T>,
    ty: types::ComponentFunc,
    name: &str,
) -> wasmtime::Result<()> {
    let Some((_, Type::Borrow(..))) = ty.params().next() else {
        bail!("function does not take borrowed resource type as first parameter");
    };
    linker.func_new_async(name, {
        let name = Arc::<str>::from(name);
        move |mut store: StoreContextMut<'_, T>, ty, params, results| {
            let name = Arc::clone(&name);
            Box::new(async move {
                ensure_owned(&name, &ty, params)?;
                let Some(Val::Resource(utxo)) = params.first() else {
                    bail!("first parameter is not a resource")
                };
                let utxo = utxo.try_into_resource::<Utxo<T::UtxoContext>>(&mut store)?;
                let &Utxo {
                    ref instance,
                    instance_idx,
                    resource,
                    ref ended,
                    ..
                } = store.data_mut().table().get(&utxo)?;
                ensure!(!ended.load(Ordering::Relaxed), "UTXO has ended");
                let instance = instance.clone();
                let idx = instance
                    .instance
                    .get_export_index(&mut store, Some(&instance_idx), name.as_ref())
                    .with_context(|| format!("`{name}` export was not found"))?;
                let params = {
                    let mut ps = Vec::with_capacity(params.len());
                    ps.push(Val::Resource(resource));
                    ps.extend_from_slice(&params[1..]);
                    ps
                };
                call_func(
                    &mut store,
                    &instance,
                    CallKind::UtxoMethod,
                    idx,
                    &params,
                    results,
                )
                .await?;
                Ok(())
            })
        }
    })
}

/// Link typed UTXO [`types::ComponentFunc`] in a [`LinkerInstance`]
#[instrument(level = "trace", skip(target, linker, ty, instance_idx))]
fn link_typed_utxo_function<T: Host>(
    target: &ContractImportTarget<'_, T>,
    linker: &mut LinkerInstance<T>,
    ty: types::ComponentFunc,
    instance_idx: &ComponentExportIndex,
    instance_name: &Arc<str>,
    name: &str,
) -> wasmtime::Result<()> {
    match name.split_once(']') {
        Some(("[static", ..)) => {
            let idx = target
                .component()
                .get_export_index(Some(instance_idx), name)
                .with_context(|| format!("`{name}` export was not found"))?;
            link_typed_utxo_main(target, linker, ty, *instance_idx, instance_name, idx, name)
        }
        Some(("[method", ..)) => link_typed_utxo_method(linker, ty, name),
        _ => bail!("unexpected typed UTXO instance function import `{name}`"),
    }
}

/// Link typed UTXO instance in a [`LinkerInstance`].
#[instrument(level = "trace", skip_all)]
fn link_typed_utxo_instance<T: Host>(
    target: ContractImportTarget<'_, T>,
    linker: &mut LinkerInstance<T>,
    ty: &types::ComponentInstance,
    name: &str,
) -> wasmtime::Result<()> {
    let component = target.component();
    let instance_idx = component
        .get_export_index(None, name)
        .with_context(|| format!("`{name}` export was not found"))?;
    let instance_name = Arc::<str>::from(name);
    for (name, types::ComponentExtern { ty, .. }) in ty.exports(component.engine()) {
        debug!(name, "linking typed UTXO instance item");
        match ty {
            types::ComponentItem::ComponentFunc(..) if name == "is" => {
                link_utxo_is(&target, linker, &instance_name)?;
            }
            types::ComponentItem::ComponentFunc(..) if name == "downcast" => {
                link_utxo_downcast(&target, linker, &instance_name)?;
            }
            types::ComponentItem::ComponentFunc(..) if name == "upcast" => {
                link_utxo_upcast(linker)?;
            }
            types::ComponentItem::ComponentFunc(ty) => {
                link_typed_utxo_function(&target, linker, ty, &instance_idx, &instance_name, name)?;
            }
            types::ComponentItem::CoreFunc(..) => {
                bail!("typed UTXO instance core function imports unsupported")
            }
            types::ComponentItem::Module(..) => {
                bail!("typed UTXO instance module imports unsupported")
            }
            types::ComponentItem::Component(..) => {
                bail!("typed UTXO instance component imports unsupported")
            }
            types::ComponentItem::ComponentInstance(..) => {
                bail!("typed UTXO instance component instance imports unsupported")
            }
            types::ComponentItem::Type(..) => {}
            types::ComponentItem::Resource(..) if name == "utxo" => {
                linker.resource(
                    "utxo",
                    ResourceType::host::<Utxo<T::UtxoContext>>(),
                    |mut store, rep| {
                        store
                            .data_mut()
                            .table()
                            .delete::<Utxo<T::UtxoContext>>(Resource::new_own(rep))?;
                        Ok(())
                    },
                )?;
            }
            types::ComponentItem::Resource(..) => {}
        }
    }
    Ok(())
}

/// Link dynamic UTXO [`types::ComponentFunc`] in a [`LinkerInstance`]
#[instrument(level = "trace", skip(linker, ty))]
fn link_dynamic_utxo_function<T: Host>(
    linker: &mut LinkerInstance<T>,
    ty: types::ComponentFunc,
    name: &str,
) -> wasmtime::Result<()> {
    let Some((_, Type::Borrow(..))) = ty.params().next() else {
        bail!("function does not take borrowed resource type as first parameter");
    };
    let export_name = Arc::<str>::from(format!("[method]utxo.{name}"));
    linker.func_new_async(name, move |mut store, ty, params, results| {
        let export_name = Arc::clone(&export_name);
        Box::new(async move {
            ensure_owned(&export_name, &ty, params)?;
            let Some(Val::Resource(utxo)) = params.first() else {
                bail!("first parameter is not a resource")
            };
            let utxo = utxo.try_into_resource::<Utxo<T::UtxoContext>>(&mut store)?;
            let &Utxo {
                ref instance,
                instance_idx,
                resource,
                ref ended,
                ..
            } = store.data_mut().table().get(&utxo)?;
            ensure!(!ended.load(Ordering::Relaxed), "UTXO has ended");
            let instance = instance.clone();
            let idx = instance
                .instance
                .get_export_index(&mut store, Some(&instance_idx), &export_name)
                .context("method export index not found")?;
            let params = {
                let mut ps = Vec::with_capacity(params.len());
                ps.push(Val::Resource(resource));
                ps.extend_from_slice(&params[1..]);
                ps
            };
            call_func(
                &mut store,
                &instance,
                CallKind::UtxoMethod,
                idx,
                &params,
                results,
            )
            .await?;
            Ok(())
        })
    })
}

/// Link dynamic UTXO instance in a [`LinkerInstance`].
#[instrument(level = "trace", skip_all)]
fn link_dynamic_utxo_instance<T: Host>(
    engine: &Engine,
    linker: &mut LinkerInstance<T>,
    ty: &types::ComponentInstance,
) -> wasmtime::Result<()> {
    for (name, types::ComponentExtern { ty, .. }) in ty.exports(engine) {
        debug!(name, "linking dynamic UTXO instance item");
        match ty {
            types::ComponentItem::ComponentFunc(ty) => {
                link_dynamic_utxo_function(linker, ty, name)?
            }
            types::ComponentItem::CoreFunc(..) => {
                bail!("dynamic UTXO instance core function imports unsupported")
            }
            types::ComponentItem::Module(..) => {
                bail!("dynamic UTXO instance module imports unsupported")
            }
            types::ComponentItem::Component(..) => {
                bail!("dynamic UTXO instance component imports unsupported")
            }
            types::ComponentItem::ComponentInstance(..) => {
                bail!("dynamic UTXO instance component instance imports unsupported")
            }
            types::ComponentItem::Type(..) | types::ComponentItem::Resource(..) => {}
        }
    }
    Ok(())
}

/// Link typed token `mint fn` in a [`LinkerInstance`]
#[instrument(level = "trace", skip_all)]
fn link_token_mint<T: Host>(
    target: &ContractImportTarget<'_, T>,
    linker: &mut LinkerInstance<T>,
    ty: types::ComponentFunc,
    instance_idx: ComponentExportIndex,
    instance_name: &Arc<str>,
    idx: ComponentExportIndex,
    name: &str,
) -> wasmtime::Result<()> {
    let mut results = ty.results();
    let (Some(Type::Own(..)), None) = (results.next(), results.next()) else {
        bail!("function does not return a single resource value")
    };
    let contract = ImportedContract::from(target);
    let instance_name = Arc::clone(instance_name);
    let export_name = Arc::<str>::from(name);
    linker.func_new_async(name, move |mut store, ty, params, results| {
        let contract = contract.clone();
        let instance_name = Arc::clone(&instance_name);
        let export_name = Arc::clone(&export_name);
        Box::new(async move {
            ensure_owned(&export_name, &ty, params)?;
            let contract = contract
                .as_contract()
                .context("contract was not initialized")?;
            let token = T::mint_token(store.as_context_mut(), |store| {
                Box::pin(async move {
                    let instance = contract.instantiate(&mut *store).await?;
                    instance
                        .construct_token(store, instance_idx, instance_name, idx, params)
                        .await
                })
            })
            .await?;
            let token = store.data_mut().table().push(token)?;
            let token = token.try_into_resource_any(store.as_context_mut())?;
            results[0] = Val::Resource(token);
            Ok(())
        })
    })
}

/// Link typed token `burn fn` in a [`LinkerInstance`]
#[instrument(level = "trace", skip_all)]
fn link_token_burn<T: Host>(
    linker: &mut LinkerInstance<T>,
    ty: types::ComponentFunc,
    name: &str,
) -> wasmtime::Result<()> {
    let Some((_, Type::Own(..))) = ty.params().next() else {
        bail!("function does not take owned resource type as the first parameter");
    };
    let export_name = Arc::<str>::from(name);
    linker.func_new_async(name, move |mut store, ty, params, results| {
        let export_name = Arc::clone(&export_name);
        Box::new(async move {
            ensure_owned(&export_name, &ty, params)?;
            let Some(Val::Resource(token)) = params.first() else {
                bail!("first parameter is not a resource")
            };
            let token = token.try_into_resource::<Token>(&mut store)?;
            let params = params[1..].to_vec();
            T::burn_token(store.as_context_mut(), token, |store, token| {
                Box::pin(async move {
                    let &Token {
                        ref instance,
                        instance_idx,
                        ..
                    } = store.data_mut().table().get(&token)?;
                    let instance = instance.clone();
                    let idx = instance
                        .instance
                        .get_export_index(&mut *store, Some(&instance_idx), &export_name)
                        .with_context(|| format!("`{export_name}` export was not found"))?;
                    let Token { resource, .. } = store.data_mut().table().delete(token)?;
                    let params = iter::once(Val::Resource(resource))
                        .chain(params)
                        .collect::<Vec<_>>();
                    call_func(
                        store,
                        &instance,
                        CallKind::TokenMethod,
                        idx,
                        &params,
                        results,
                    )
                    .await
                })
            })
            .await
        })
    })
}

/// Link typed token method in a [`LinkerInstance`]
#[instrument(level = "trace", skip_all)]
fn link_token_method<T: Host>(
    linker: &mut LinkerInstance<T>,
    ty: types::ComponentFunc,
    name: &str,
) -> wasmtime::Result<()> {
    let Some((_, Type::Borrow(token_ty))) = ty.params().next() else {
        bail!("function does not take borrowed resource type as first parameter");
    };
    ensure!(
        !ty.params()
            .skip(1)
            .map(|(.., ty)| ty)
            .chain(ty.results())
            .any(|ty| holds(&ty, &|ty| *ty == Type::Own(token_ty))),
        "typed token method must not take or return an owned token of its own type"
    );
    let export_name = Arc::<str>::from(name);
    linker.func_new_async(name, move |mut store, ty, params, results| {
        let export_name = Arc::clone(&export_name);
        Box::new(async move {
            ensure_owned(&export_name, &ty, params)?;
            let Some(Val::Resource(token)) = params.first() else {
                bail!("first parameter is not a resource")
            };
            let token = token.try_into_resource::<Token>(&mut store)?;
            let &Token {
                ref instance,
                instance_idx,
                resource,
                ..
            } = store.data_mut().table().get(&token)?;
            let instance = instance.clone();
            let idx = instance
                .instance
                .get_export_index(&mut store, Some(&instance_idx), &export_name)
                .with_context(|| format!("`{export_name}` export was not found"))?;
            let params = iter::once(Val::Resource(resource))
                .chain(params[1..].iter().cloned())
                .collect::<Vec<_>>();
            call_func(
                &mut store,
                &instance,
                CallKind::TokenMethod,
                idx,
                &params,
                results,
            )
            .await
        })
    })
}

/// Link token detach.
#[instrument(level = "trace", skip_all)]
fn link_token_detach<T: Host>(
    target: &ContractImportTarget<'_, T>,
    linker: &mut LinkerInstance<T>,
    instance_name: &Arc<str>,
) -> wasmtime::Result<()> {
    let external_id = Arc::clone(target.external_id());
    let instance_name = Arc::clone(instance_name);
    linker.func_wrap_async(
        "detach",
        move |mut store, (utxo,): (Resource<Utxo<T::UtxoContext>>,)| {
            let external_id = Arc::clone(&external_id);
            let instance_name = Arc::clone(&instance_name);
            Box::new(async move {
                ensure_outside_token_hook(store.data_mut())?;
                let ended = store.data_mut().table().get(&utxo).map(Utxo::has_ended)?;
                ensure!(!ended, "UTXO has ended");
                let store = store.as_context_mut();
                let token = T::detach_token(store, utxo, &external_id, &instance_name, {
                    let external_id = Arc::clone(&external_id);
                    let instance_name = Arc::clone(&instance_name);
                    |store, utxo| {
                        Box::pin(async move {
                            let Utxo { tokens, .. } = store.data_mut().table().get(&utxo)?;
                            let tokens = Arc::clone(tokens);
                            let token = {
                                let mut tokens =
                                    tokens.lock().map_err(|err| format_err!("{err}"))?;
                                let idx = tokens.iter().rposition(|token| {
                                    token.external_id == external_id
                                        && token.instance_name == instance_name
                                });
                                idx.map(|idx| tokens.remove(idx))
                            };
                            let Some(token) = token else {
                                return Ok(None);
                            };
                            let idx = token
                                .instance
                                .instance
                                .get_export_index(
                                    &mut *store,
                                    Some(&token.instance_idx),
                                    "[method]token.detach",
                                )
                                .context("`[method]token.detach` export was not found")?;
                            let utxo = utxo.try_into_resource_any(&mut *store)?;
                            call_token_hook(&mut *store, &token, idx, utxo).await?;
                            let token = store.data_mut().table().push(token)?;
                            Ok(Some(token))
                        })
                    }
                })
                .await?;
                Ok((token,))
            })
        },
    )
}

/// Link token type test.
#[instrument(level = "trace", skip_all)]
fn link_token_is<T: Host>(
    target: &ContractImportTarget<'_, T>,
    linker: &mut LinkerInstance<T>,
    instance_name: &Arc<str>,
) -> wasmtime::Result<()> {
    let external_id = Arc::clone(target.external_id());
    let instance_name = Arc::clone(instance_name);
    linker.func_wrap("is", move |mut store, (token,): (Resource<Token>,)| {
        let entry = store.data_mut().table().get(&token)?;
        Ok((entry.external_id == external_id && entry.instance_name == instance_name,))
    })
}

/// Link token downcast, which traps if the token has another type.
#[instrument(level = "trace", skip_all)]
fn link_token_downcast<T: Host>(
    target: &ContractImportTarget<'_, T>,
    linker: &mut LinkerInstance<T>,
    instance_name: &Arc<str>,
) -> wasmtime::Result<()> {
    let external_id = Arc::clone(target.external_id());
    let instance_name = Arc::clone(instance_name);
    linker.func_wrap("downcast", move |mut store, (token,)| {
        let entry = store.data_mut().table().get::<Token>(&token)?;
        if entry.external_id != external_id || entry.instance_name != instance_name {
            bail!("cannot downcast a token of another type");
        }
        Ok((token,))
    })
}

/// Link token upcast.
#[instrument(level = "trace", skip_all)]
fn link_token_upcast<T: Host>(linker: &mut LinkerInstance<T>) -> wasmtime::Result<()> {
    linker.func_wrap("upcast", |_store, (token,): (Resource<Token>,)| {
        Ok((token,))
    })
}

/// Link typed token [`types::ComponentFunc`] in a [`LinkerInstance`]
#[instrument(level = "trace", skip(target, linker, ty, instance_idx))]
fn link_typed_token_function<T: Host>(
    target: &ContractImportTarget<'_, T>,
    linker: &mut LinkerInstance<T>,
    ty: types::ComponentFunc,
    instance_idx: &ComponentExportIndex,
    instance_name: &Arc<str>,
    token_ty: ResourceType,
    name: &str,
) -> wasmtime::Result<()> {
    let idx = target
        .component()
        .get_export_index(Some(instance_idx), name)
        .with_context(|| format!("`{name}` export was not found"))?;
    match name.split_once(']') {
        Some(("[static", ..)) => {
            ensure_mint_or_burn(&ty, token_ty)?;
            let params = {
                let mut ty = ty.params().map(|(_, ty)| ty);
                (ty.next(), ty.next())
            };
            let results = {
                let mut ty = ty.results();
                (ty.next(), ty.next())
            };
            match (params, results) {
                ((..), (Some(Type::Own(resource_ty)), None)) if resource_ty == token_ty => {
                    link_token_mint(target, linker, ty, *instance_idx, instance_name, idx, name)
                }
                ((Some(Type::Own(resource_ty)), ..), (..)) if resource_ty == token_ty => {
                    link_token_burn(linker, ty, name)
                }
                _ => bail!("failed to classify typed token function"),
            }
        }
        Some(("[method", "token.attach" | "token.detach")) => {
            bail!("token hook `{name}` cannot be imported")
        }
        Some(("[method", ..)) => link_token_method(linker, ty, name),
        _ => bail!("unexpected typed token instance function import `{name}`"),
    }
}

/// Link typed token instance in a [`LinkerInstance`].
#[instrument(level = "trace", skip_all)]
fn link_typed_token_instance<T: Host>(
    target: ContractImportTarget<'_, T>,
    linker: &mut LinkerInstance<T>,
    ty: &types::ComponentInstance,
    name: &str,
) -> wasmtime::Result<()> {
    let component = target.component();
    let instance_idx = component
        .get_export_index(None, name)
        .with_context(|| format!("`{name}` export was not found"))?;
    let instance_name = Arc::<str>::from(name);
    let Some(types::ComponentExtern {
        ty: types::ComponentItem::Resource(token_ty),
        ..
    }) = ty.get_export(component.engine(), "token")
    else {
        bail!("`token` resource was not found");
    };
    for (name, types::ComponentExtern { ty, .. }) in ty.exports(component.engine()) {
        debug!(name, "linking typed token instance item");
        match ty {
            types::ComponentItem::ComponentFunc(..) if name == "is" => {
                link_token_is(&target, linker, &instance_name)?;
            }
            types::ComponentItem::ComponentFunc(..) if name == "downcast" => {
                link_token_downcast(&target, linker, &instance_name)?;
            }
            types::ComponentItem::ComponentFunc(..) if name == "upcast" => {
                link_token_upcast(linker)?;
            }
            types::ComponentItem::ComponentFunc(..) if name == "detach" => {
                link_token_detach(&target, linker, &instance_name)?;
            }
            types::ComponentItem::ComponentFunc(ty) => {
                link_typed_token_function(
                    &target,
                    linker,
                    ty,
                    &instance_idx,
                    &instance_name,
                    token_ty,
                    name,
                )?;
            }
            types::ComponentItem::CoreFunc(..) => {
                bail!("typed token instance core function imports unsupported")
            }
            types::ComponentItem::Module(..) => {
                bail!("typed token instance module imports unsupported")
            }
            types::ComponentItem::Component(..) => {
                bail!("typed token instance component imports unsupported")
            }
            types::ComponentItem::ComponentInstance(..) => {
                bail!("typed token instance component instance imports unsupported")
            }
            types::ComponentItem::Type(..) => {}
            types::ComponentItem::Resource(..) if name == "token" => {
                linker.resource("token", ResourceType::host::<Token>(), |store, rep| {
                    T::drop_token(store, Resource::new_own(rep))
                })?;
            }
            types::ComponentItem::Resource(..) => {}
        }
    }
    Ok(())
}

/// Link coordination script [`types::ComponentFunc`] in a [`LinkerInstance`]
#[instrument(level = "trace", skip(contract, linker))]
fn link_coordination_script_function<T: Host>(
    contract: Contract<T>,
    linker: &mut LinkerInstance<T>,
    name: &str,
) -> wasmtime::Result<()> {
    let export = contract.get_coordination_script(name)?;
    let export_name = Arc::<str>::from(name);
    linker.func_new_async(name, move |mut store, ty, params, results| {
        let export = export.clone();
        let contract = contract.clone();
        let export_name = Arc::clone(&export_name);
        Box::new(async move {
            ensure_owned(&export_name, &ty, params)?;
            let instance = contract.instantiate(&mut store).await?;
            instance
                .call_coordination_script(&mut store, &export, params, results)
                .await
        })
    })
}

/// Link coordination script instance in a [`LinkerInstance`].
#[instrument(level = "trace", skip(engine, linker, contracts, ty))]
fn link_coordination_script_instance<T: Host>(
    engine: &Engine,
    linker: &mut LinkerInstance<T>,
    contracts: &impl ContractLookup<T>,
    ty: &types::ComponentInstance,
) -> wasmtime::Result<()> {
    for (
        name,
        types::ComponentExtern {
            ty, external_id, ..
        },
    ) in ty.exports(engine)
    {
        debug!(name, "linking coordination script instance item");
        match ty {
            types::ComponentItem::ComponentFunc(..) => {
                let external_id = external_id.with_context(|| {
                    format!("`external-id` missing for coordination script import `{name}`")
                })?;
                let contract = contracts.get_contract(external_id).with_context(|| {
                    format!("failed to get contract for coordination script import `{name}`")
                })?;
                link_coordination_script_function(contract, linker, name)?;
            }
            types::ComponentItem::CoreFunc(..) => {
                bail!("coordination script instance core function imports unsupported")
            }
            types::ComponentItem::Module(..) => {
                bail!("coordination script instance module imports unsupported")
            }
            types::ComponentItem::Component(..) => {
                bail!("coordination script instance component imports unsupported")
            }
            types::ComponentItem::ComponentInstance(..) => {
                bail!("coordination script instance component instance imports unsupported")
            }
            types::ComponentItem::Type(..) | types::ComponentItem::Resource(..) => {}
        }
    }
    Ok(())
}

/// Link non-std instance in a [`LinkerInstance`].
#[instrument(level = "trace", skip(contract, component, linker, contracts, ty))]
#[allow(clippy::too_many_arguments)]
fn link_instance<T: Host>(
    contract: &Arc<OnceLock<Contract<T>>>,
    component: &Component,
    self_external_id: &Arc<str>,
    linker: &mut LinkerInstance<T>,
    contracts: &impl ContractLookup<T>,
    ty: &types::ComponentInstance,
    name: &str,
    external_id: Option<&str>,
) -> wasmtime::Result<()> {
    debug_assert!(!name.starts_with("starstream:std"));

    let engine = component.engine();
    match (
        name.split_once('/'),
        ty.get_export(engine, "utxo"),
        ty.get_export(engine, "token"),
    ) {
        (Some(("starstream:utxo", name)), ..) => {
            let external_id = external_id
                .with_context(|| format!("`external-id` missing for typed UTXO import `{name}`"))?;
            let contract = contracts.get_contract(external_id).with_context(|| {
                format!("failed to get contract for typed UTXO import `{name}`")
            })?;
            link_typed_utxo_instance(ContractImportTarget::External(contract), linker, ty, name)
        }

        (Some(("starstream:token", name)), ..) => {
            let external_id = external_id.with_context(|| {
                format!("`external-id` missing for typed token import `{name}`")
            })?;
            let contract = contracts.get_contract(external_id).with_context(|| {
                format!("failed to get contract for typed token import `{name}`")
            })?;
            link_typed_token_instance(ContractImportTarget::External(contract), linker, ty, name)
        }

        (
            Some(("starstream:self", name)),
            Some(types::ComponentExtern {
                ty: types::ComponentItem::Resource(..),
                ..
            }),
            None,
        ) => link_typed_utxo_instance(
            ContractImportTarget::This {
                contract,
                component,
                external_id: self_external_id,
            },
            linker,
            ty,
            name,
        ),

        (
            Some(("starstream:self", name)),
            None,
            Some(types::ComponentExtern {
                ty: types::ComponentItem::Resource(..),
                ..
            }),
        ) => link_typed_token_instance(
            ContractImportTarget::This {
                contract,
                component,
                external_id: self_external_id,
            },
            linker,
            ty,
            name,
        ),

        (
            Some(("starstream:self", ..)),
            Some(types::ComponentExtern {
                ty: types::ComponentItem::Resource(..),
                ..
            }),
            Some(types::ComponentExtern {
                ty: types::ComponentItem::Resource(..),
                ..
            }),
        ) => bail!("both `utxo` and `token` resources exported by instance `{name}` import"),

        (Some(("starstream:self", ..)), ..) => {
            bail!("failed to classify `{name}` instance import")
        }

        (Some(("starstream:events", name)), ..) => link_event_instance(engine, linker, ty, name),

        (Some(("starstream:effects", name)), ..) => link_effect_instance(engine, linker, ty, name),

        (Some(("starstream:contract", "dynamic-utxo")), ..) => {
            link_dynamic_utxo_instance(engine, linker, ty)
        }

        (Some(("starstream:contract", "scripts")), ..) => {
            link_coordination_script_instance(engine, linker, contracts, ty)
        }

        _ => bail!("unexpected instance import `{name}`"),
    }
}

/// Link imports of the contract.
#[instrument(level = "trace", skip_all)]
fn link_imports<T: Host>(
    contract: &Arc<OnceLock<Contract<T>>>,
    component: &Component,
    self_external_id: &Arc<str>,
    linker: &mut Linker<T>,
    contracts: &impl ContractLookup<T>,
) -> wasmtime::Result<()> {
    for (
        name,
        types::ComponentExtern {
            ty, external_id, ..
        },
    ) in component.component_type().imports(component.engine())
    {
        match ty {
            types::ComponentItem::ComponentFunc(..) => {
                bail!("root instance function imports unsupported")
            }
            types::ComponentItem::CoreFunc(..) => {
                bail!("core function imports unsupported")
            }
            types::ComponentItem::Module(..) => bail!("module imports unsupported"),
            types::ComponentItem::Component(..) => bail!("component imports unsupported"),
            types::ComponentItem::ComponentInstance(ty) => {
                if name.starts_with("starstream:std") {
                    debug!(?name, "skipping `starstream:std` import");
                    continue;
                }
                let mut linker = linker
                    .instance(name)
                    .with_context(|| format!("failed to instantiate `{name}` in the linker"))?;
                debug!(?name, "linking root instance");
                link_instance(
                    contract,
                    component,
                    self_external_id,
                    &mut linker,
                    contracts,
                    &ty,
                    name,
                    external_id,
                )?;
            }
            types::ComponentItem::Type(..) => {}
            types::ComponentItem::Resource(..) => {
                debug!(?name, "skip root instance resource import")
            }
        }
    }
    Ok(())
}

/// Compiled, pre-instantiated Starstream contract
pub struct Contract<T: 'static> {
    pre: InstancePre<T>,
    ty: types::Component,
    external_id: Arc<str>,
}

impl<T: 'static> Clone for Contract<T> {
    fn clone(&self) -> Self {
        Self {
            pre: self.pre.clone(),
            ty: self.ty.clone(),
            external_id: Arc::clone(&self.external_id),
        }
    }
}

fn link_builtin<T: Host>(linker: &mut Linker<T>) -> wasmtime::Result<()> {
    let mut linker = linker
        .instance("starstream:std/builtin")
        .context("failed to instantiate `starstream:std/builtin` in the linker")?;

    // `resource utxo`
    linker.resource(
        "utxo",
        ResourceType::host::<Utxo<T::UtxoContext>>(),
        |store, cx| T::drop_utxo(store, Resource::new_own(cx)),
    )?;
    linker.func_wrap("[method]utxo.has-method", |store, (cx, hash)| {
        let ret = T::has_method(store, cx, hash)?;
        Ok((ret,))
    })?;

    // `resource token`
    linker.resource("token", ResourceType::host::<Token>(), |store, cx| {
        T::drop_token(store, Resource::new_own(cx))
    })?;

    // Effect handling.
    linker.func_wrap("push-effect-handler-frame", |mut store, (id,): (u32,)| {
        let Some(frame) = store.data_mut().starstream().instance_stack.last() else {
            bail!("no current instance on stack to associate with push-effect-handler-frame");
        };
        let instance = frame.instance.clone();
        store
            .data_mut()
            .starstream()
            .effect_stack
            .push(EffectStackFrame {
                instance,
                id,
                effects_handled: Default::default(),
            });
        Ok(())
    })?;
    linker.func_wrap(
        "add-effect-handler",
        |mut store, (hash,): ((u64, u64, u64, u64),)| {
            let hash = [hash.0, hash.1, hash.2, hash.3];
            let Some(last) = store.data_mut().starstream().effect_stack.last_mut() else {
                bail!("no effect handler frame on stack");
            };
            last.effects_handled.insert(hash);
            Ok(())
        },
    )?;
    linker.func_wrap("pop-effect-handler-frame", |mut store, ()| {
        // It might be nice to enforce matching Instance here, but it doesn't impl PartialEq.
        let Some(_) = store.data_mut().starstream().effect_stack.pop() else {
            bail!("no effect handler frame on stack");
        };
        Ok(())
    })?;

    // Token attach.
    linker.func_wrap_async(
        "attach",
        |mut store, (token, utxo): (Resource<Token>, Resource<Utxo<T::UtxoContext>>)| {
            Box::new(async move {
                ensure_outside_token_hook(store.data_mut())?;
                let ended = store.data_mut().table().get(&utxo).map(Utxo::has_ended)?;
                ensure!(!ended, "UTXO has ended");
                ensure!(
                    token.owned(),
                    "`attach` was passed a borrowed handle in parameter `t`, handles must be owned"
                );
                T::attach_token(store.as_context_mut(), token, utxo, |store, token, utxo| {
                    Box::pin(async move {
                        let token = store.data_mut().table().delete(token)?;
                        let idx = token
                            .instance
                            .instance
                            .get_export_index(
                                &mut *store,
                                Some(&token.instance_idx),
                                "[method]token.attach",
                            )
                            .context("`[method]token.attach` export was not found")?;
                        let Utxo { ended, tokens, .. } = store.data_mut().table().get(&utxo)?;
                        let ended = Arc::clone(ended);
                        let tokens = Arc::clone(tokens);
                        let utxo = utxo.try_into_resource_any(&mut *store)?;
                        call_token_hook(&mut *store, &token, idx, utxo).await?;
                        ensure!(!ended.load(Ordering::Relaxed), "UTXO has ended");
                        let mut tokens = tokens.lock().map_err(|err| format_err!("{err}"))?;
                        tokens.push(token);
                        Ok(())
                    })
                })
                .await
            })
        },
    )?;

    // Assert same contract.
    linker.func_wrap(
        "assert-coordination-script-is-from-this-contract",
        |mut store, ()| -> Result<(), wasmtime::Error> {
            // Check that top frame is Utxo or Token method.
            let Some((last, rest)) = store.data_mut().starstream().instance_stack.split_last()
            else {
                bail!("no current instance on stack to associate with assert-coordination-script-is-from-this-contract");
            };
            if !matches!(last.kind, CallKind::UtxoMethod | CallKind::TokenMethod) {
                bail!("assert-coordination-script-is-from-this-contract can only be called from a Utxo or Token method");
            }
            let last_id = &last.instance.external_id;
            // Walk stack for the calling coordination script.
            let script = rest
                .iter()
                .rev()
                .find(|f| f.kind == CallKind::CoordinationScript)
                .context("private method called outside of a coordination script")?;
            let script_id = &script.instance.external_id;
            if last_id != script_id {
                bail!("private method called by outside coordination script (assert-coordination-script-is-from-this-contract failed)");
            }
            Ok(())
        },
    )?;

    Ok(())
}

fn ensure_outside_token_hook(host: &mut impl Host) -> wasmtime::Result<()> {
    if host.starstream().in_token_hook {
        bail!("a token `attach` or `detach` hook cannot attach or detach tokens");
    }
    Ok(())
}

async fn call_token_hook<T: Host>(
    store: &mut StoreContextMut<'_, T>,
    token: &Token,
    idx: ComponentExportIndex,
    utxo: ResourceAny,
) -> wasmtime::Result<()> {
    store.data_mut().starstream().in_token_hook = true;
    let result = call_func(
        &mut *store,
        &token.instance,
        CallKind::TokenMethod,
        idx,
        &[Val::Resource(token.resource), Val::Resource(utxo)],
        &mut [],
    )
    .await;
    store.data_mut().starstream().in_token_hook = false;
    result
}

fn link_utxo_context<T: Host>(linker: &mut Linker<T>) -> wasmtime::Result<()> {
    let mut linker = linker
        .instance("starstream:std/utxo-context")
        .context("failed to instantiate `starstream:std/utxo-context` in the linker")?;

    linker.resource(
        "utxo-context",
        ResourceType::host::<UtxoContext<T::UtxoContext>>(),
        |mut store, rep| {
            let cx = Resource::<UtxoContext<T::UtxoContext>>::new_own(rep);
            let utxo_cx = store.data_mut().table().get(&cx)?;
            utxo_cx.ended.store(true, Ordering::Relaxed);
            T::drop_utxo_context(store, cx)
        },
    )?;
    linker.func_wrap(
        "[method]utxo-context.implements-method",
        |store, (cx, hash)| T::implements_method(store, cx, hash),
    )?;
    linker.func_wrap("[method]utxo-context.resume", |store, (cx,)| {
        T::resume(store, cx)
    })?;
    for i in 0..4 {
        linker.func_wrap(
            &format!("[method]utxo-context.coroutine-id-self-seed{i}"),
            move |mut store: StoreContextMut<T>,
                  (cx,): (Resource<UtxoContext<T::UtxoContext>>,)| {
                let cx = store.data_mut().table().get(&cx)?;
                let (words, ..) = cx.seed.as_chunks();
                Ok((u64::from_le_bytes(words[i]),))
            },
        )?;
    }
    linker.func_wrap(
        "[method]utxo-context.coroutine-id-self-index",
        |mut store: StoreContextMut<T>, (cx,): (Resource<UtxoContext<T::UtxoContext>>,)| {
            let cx = store.data_mut().table().get(&cx)?;
            Ok((cx.index,))
        },
    )?;
    Ok(())
}

fn lookup_get_storage_export(
    component: &Component,
    instance: ComponentExportIndex,
    resource_ty: ResourceType,
    storage_ty: &types::Record,
) -> wasmtime::Result<ComponentExportIndex> {
    let (ty, idx) = component
        .get_export(Some(&instance), "get-storage")
        .context("`get-storage` export not found")?;
    let types::ComponentItem::ComponentFunc(ty) = ty else {
        bail!("`get-storage` export is not a function")
    };
    let mut params = ty.params();
    let (Some((_, Type::Borrow(param_resource_ty))), None) = (params.next(), params.next()) else {
        bail!("`get-storage` does not take borrowed resource type as the only parameter");
    };
    if param_resource_ty != resource_ty {
        bail!("`get-storage` resource type does not match expected resource type");
    }
    let mut results = ty.results();
    let (Some(Type::Record(record_ty)), None) = (results.next(), results.next()) else {
        bail!("`get-storage` does not return a record as the only return value");
    };
    if record_ty != *storage_ty {
        bail!("`get-storage` record type does not match storage type");
    }
    Ok(idx)
}

impl<T: Host> Contract<T> {
    /// Pre-instantiate a Starstream [Contract]
    ///
    /// `external_id` identifies the contract: `is` and `downcast` accept UTXOs and tokens
    /// constructed by any [Contract] with the same `external_id` and export name.
    /// The ledger identifies a contract by the `encode_digest` of the sha2-256 digest of its original component Wasm.
    #[instrument(level = "trace", skip_all)]
    pub fn new(
        component: &Component,
        external_id: &str,
        contracts: impl ContractLookup<T>,
    ) -> wasmtime::Result<Self> {
        let contract = Arc::default();
        let external_id = Arc::from(external_id);

        let mut linker = Linker::new(component.engine());

        debug!("linking component imports");
        bindings::Host_::add_to_linker::<_, HasSelf<_>>(&mut linker, |cx| cx)
            .context("failed to link generated bindings")?;
        link_builtin(&mut linker).context("failed to link `starstream:std/builtin`")?;
        link_utxo_context(&mut linker).context("failed to link `starstream:std/utxo-context`")?;
        link_imports(&contract, component, &external_id, &mut linker, &contracts)?;

        let ty = linker
            .substituted_component_type(component)
            .context("failed to derive component type")?;

        debug!("pre-instantiating component");
        let pre = linker
            .instantiate_pre(component)
            .context("failed to pre-instantiate component")?;

        let this = Self {
            pre,
            ty,
            external_id,
        };
        let Ok(()) = contract.set(this.clone()) else {
            bail!("contract initialized twice")
        };
        Ok(this)
    }

    pub fn ty(&self) -> &types::Component {
        &self.ty
    }

    pub fn component(&self) -> &Component {
        self.pre.component()
    }

    #[must_use]
    pub fn external_id(&self) -> &str {
        &self.external_id
    }

    #[instrument(level = "trace", skip_all)]
    fn get_utxo_typed(
        &self,
        name: &str,
        instance_ty: types::ComponentInstance,
    ) -> wasmtime::Result<UtxoExport> {
        fn set_storage(
            component: &Component,
            instance_ty: &types::ComponentInstance,
            instance_idx: ComponentExportIndex,
            utxo_ty: ResourceType,
            utxo_cx_ty: ResourceType,
            storage_ty: &types::Record,
        ) -> wasmtime::Result<ComponentExportIndex> {
            let idx = component
                .get_export_index(Some(&instance_idx), "set-storage")
                .context("`set-storage` export index not found")?;
            let ty = instance_ty
                .get_export(component.engine(), "set-storage")
                .context("`set-storage` export not found")?;
            let types::ComponentExtern {
                ty: types::ComponentItem::ComponentFunc(ty),
                ..
            } = ty
            else {
                bail!("`set-storage` export is not a function")
            };
            let mut params = ty.params();
            let (Some((_, Type::Own(resource_ty))), Some((_, Type::Record(record_ty))), None) =
                (params.next(), params.next(), params.next())
            else {
                bail!("`set-storage` does not take owned resource and a record as parameters");
            };
            if resource_ty != utxo_cx_ty {
                bail!("`set-storage` resource type does not match UTXO context type");
            }
            if record_ty != *storage_ty {
                bail!("`set-storage` record type does not match storage type");
            }
            let mut results = ty.results();
            let (Some(Type::Own(resource_ty)), None) = (results.next(), results.next()) else {
                bail!("`set-storage` does not return an owned resource as the only return value");
            };
            if resource_ty != utxo_ty {
                bail!("`set-storage` resource type does not match UTXO resource type");
            }
            Ok(idx)
        }

        let engine = self.pre.engine();
        let component = self.pre.component();
        let instance_idx = component
            .get_export_index(None, name)
            .context("export not found")?;
        let Some(types::ComponentExtern {
            ty: types::ComponentItem::Resource(utxo_ty),
            ..
        }) = instance_ty.get_export(engine, "utxo")
        else {
            bail!("instance does not export `utxo` resource")
        };
        let storage = instance_ty
            .get_export(engine, "storage")
            .map(|types::ComponentExtern { ty, .. }| {
                let types::ComponentItem::Type(Type::Record(storage_ty)) = ty else {
                    bail!("`storage` export is not a record")
                };
                let get = lookup_get_storage_export(component, instance_idx, utxo_ty, &storage_ty)?;
                let set = set_storage(
                    component,
                    &instance_ty,
                    instance_idx,
                    utxo_ty,
                    ResourceType::host::<UtxoContext<T::UtxoContext>>(),
                    &storage_ty,
                )?;
                Ok(StorageExport {
                    ty: storage_ty,
                    get,
                    set,
                })
            })
            .transpose()?;
        Ok(UtxoExport {
            resource_ty: utxo_ty,
            instance_ty,
            instance_idx,
            instance_name: name.into(),
            storage,
        })
    }

    /// Get UTXO export by name
    #[instrument(level = "trace", skip_all)]
    pub fn get_utxo(&self, name: &str) -> wasmtime::Result<UtxoExport> {
        let types::ComponentExtern { ty, .. } = self
            .ty
            .get_export(self.pre.engine(), name)
            .context("export not found")?;
        let types::ComponentItem::ComponentInstance(ty) = ty else {
            bail!("export is not an instance")
        };
        self.get_utxo_typed(name, ty)
    }

    /// Iterate over exported UTXOs along with their names
    #[instrument(level = "trace", skip_all)]
    pub fn utxos(&self) -> impl Iterator<Item = (&str, wasmtime::Result<UtxoExport>)> {
        let engine = self.pre.engine();
        self.ty.exports(engine).filter_map(
            move |(name, types::ComponentExtern { ty, .. })| match ty {
                types::ComponentItem::ComponentInstance(ty) => {
                    let Some(types::ComponentExtern {
                        ty: types::ComponentItem::Resource(..),
                        ..
                    }) = ty.get_export(engine, "utxo")
                    else {
                        return None;
                    };
                    Some((name, self.get_utxo_typed(name, ty)))
                }
                _ => None,
            },
        )
    }

    #[instrument(level = "trace", skip_all)]
    fn get_token_typed(
        component: &Component,
        name: &str,
        instance_ty: types::ComponentInstance,
    ) -> wasmtime::Result<TokenExport> {
        fn set_storage(
            component: &Component,
            instance: ComponentExportIndex,
            token_ty: ResourceType,
            storage_ty: &types::Record,
        ) -> wasmtime::Result<ComponentExportIndex> {
            let (ty, idx) = component
                .get_export(Some(&instance), "set-storage")
                .context("`set-storage` export not found")?;
            let types::ComponentItem::ComponentFunc(ty) = ty else {
                bail!("`set-storage` export is not a function")
            };
            let mut params = ty.params();
            let (Some((_, Type::Record(record_ty))), None) = (params.next(), params.next()) else {
                bail!("`set-storage` does not take owned resource and a record as parameters");
            };
            if record_ty != *storage_ty {
                bail!("`set-storage` record type does not match storage type");
            }
            let mut results = ty.results();
            let (Some(Type::Own(resource_ty)), None) = (results.next(), results.next()) else {
                bail!("`set-storage` does not return an owned resource as the only return value");
            };
            if resource_ty != token_ty {
                bail!("`set-storage` resource type does not match token resource type");
            }
            Ok(idx)
        }

        fn attach(
            component: &Component,
            instance_ty: &types::ComponentInstance,
            instance: ComponentExportIndex,
            token_ty: ResourceType,
            utxo_ty: ResourceType,
        ) -> wasmtime::Result<ComponentExportIndex> {
            let idx = component
                .get_export_index(Some(&instance), "[method]token.attach")
                .context("`[method]token.attach` export index not found")?;
            let types::ComponentExtern { ty, .. } = instance_ty
                .get_export(component.engine(), "[method]token.attach")
                .context("`[method]token.attach` export not found")?;
            let types::ComponentItem::ComponentFunc(ty) = ty else {
                bail!("`[method]token.attach` export is not a function")
            };
            let mut params = ty.params();
            let (Some((_, Type::Borrow(param_0_ty))), Some((_, Type::Borrow(param_1_ty))), None) =
                (params.next(), params.next(), params.next())
            else {
                bail!(
                    "`[method]token.attach` does not take two borrowed resources as the only parameters"
                );
            };
            ensure!(
                param_0_ty == token_ty,
                "`[method]token.attach` first parameter does does not match token resource type"
            );
            ensure!(
                param_1_ty == utxo_ty,
                "`[method]token.attach` second parameter does does not match builtin UTXO resource type"
            );
            ensure!(
                ty.results().len() == 0,
                "`[method]token.attach` should not return anything"
            );
            Ok(idx)
        }

        fn detach(
            component: &Component,
            instance_ty: &types::ComponentInstance,
            instance: ComponentExportIndex,
            token_ty: ResourceType,
            utxo_ty: ResourceType,
        ) -> wasmtime::Result<ComponentExportIndex> {
            let idx = component
                .get_export_index(Some(&instance), "[method]token.detach")
                .context("`[method]token.detach` export index not found")?;
            let types::ComponentExtern { ty, .. } = instance_ty
                .get_export(component.engine(), "[method]token.detach")
                .context("`[method]token.detach` export not found")?;
            let types::ComponentItem::ComponentFunc(ty) = ty else {
                bail!("`[method]token.detach` export is not a function")
            };
            let mut params = ty.params();
            let (Some((_, Type::Borrow(param_0_ty))), Some((_, Type::Borrow(param_1_ty))), None) =
                (params.next(), params.next(), params.next())
            else {
                bail!(
                    "`[method]token.detach` does not take two borrowed resources as the only parameters"
                );
            };
            ensure!(
                param_0_ty == token_ty,
                "`[method]token.detach` first parameter does does not match token resource type"
            );
            ensure!(
                param_1_ty == utxo_ty,
                "`[method]token.detach` second parameter does does not match builtin UTXO resource type"
            );
            ensure!(
                ty.results().len() == 0,
                "`[method]token.detach` should not return anything"
            );
            Ok(idx)
        }

        let engine = component.engine();
        let instance_idx = component
            .get_export_index(None, name)
            .context("export not found")?;
        let Some(types::ComponentExtern {
            ty: types::ComponentItem::Resource(token_ty),
            ..
        }) = instance_ty.get_export(engine, "token")
        else {
            bail!("instance does not export `token` resource")
        };
        let types::ComponentExtern { ty: storage_ty, .. } = instance_ty
            .get_export(engine, "storage")
            .context("instance does export `storage`")?;
        let types::ComponentItem::Type(Type::Record(storage_ty)) = storage_ty else {
            bail!("`storage` export is not a record")
        };

        let get_storage =
            lookup_get_storage_export(component, instance_idx, token_ty, &storage_ty)?;
        let set_storage = set_storage(component, instance_idx, token_ty, &storage_ty)?;

        let utxo_ty = ResourceType::host::<Utxo<T::UtxoContext>>();
        let attach = attach(component, &instance_ty, instance_idx, token_ty, utxo_ty)?;
        let detach = detach(component, &instance_ty, instance_idx, token_ty, utxo_ty)?;
        Ok(TokenExport {
            resource_ty: token_ty,
            instance_ty,
            instance_idx,
            instance_name: name.into(),
            storage: StorageExport {
                ty: storage_ty,
                get: get_storage,
                set: set_storage,
            },
            attach,
            detach,
        })
    }

    /// Get token export by name
    #[instrument(level = "trace", skip_all)]
    pub fn get_token(&self, name: &str) -> wasmtime::Result<TokenExport> {
        let types::ComponentExtern { ty, .. } = self
            .ty
            .get_export(self.pre.engine(), name)
            .context("export not found")?;
        let types::ComponentItem::ComponentInstance(ty) = ty else {
            bail!("export is not an instance")
        };
        Self::get_token_typed(self.pre.component(), name, ty)
    }

    /// Iterate over exported tokens along with their names
    #[instrument(level = "trace", skip_all)]
    pub fn tokens(&self) -> impl Iterator<Item = (&str, wasmtime::Result<TokenExport>)> {
        let engine = self.pre.engine();
        self.ty.exports(engine).filter_map(
            move |(name, types::ComponentExtern { ty, .. })| match ty {
                types::ComponentItem::ComponentInstance(ty) => {
                    let Some(types::ComponentExtern {
                        ty: types::ComponentItem::Resource(..),
                        ..
                    }) = ty.get_export(engine, "token")
                    else {
                        return None;
                    };
                    Some((name, Self::get_token_typed(self.pre.component(), name, ty)))
                }
                _ => None,
            },
        )
    }

    #[instrument(level = "trace", skip_all)]
    fn get_utxo_main_typed(
        &self,
        utxo: &UtxoExport,
        name: &str,
        ty: types::ComponentFunc,
    ) -> wasmtime::Result<UtxoMainExport> {
        let idx = self
            .pre
            .component()
            .get_export_index(Some(&utxo.instance_idx), name)
            .context("export not found")?;

        let (Some(Type::Own(resource_ty)), None) = ({
            let mut results = ty.results();
            (results.next(), results.next())
        }) else {
            bail!("function does not return a single resource value")
        };
        if resource_ty != utxo.resource_ty {
            bail!("function return value does not match UTXO resource type");
        }
        Ok(UtxoMainExport { ty, idx })
    }

    /// Get a `main fn` of an exported UTXO by name
    #[instrument(level = "trace", skip_all)]
    pub fn get_utxo_main(&self, utxo: &UtxoExport, name: &str) -> wasmtime::Result<UtxoMainExport> {
        let types::ComponentExtern { ty, .. } = utxo
            .instance_ty
            .get_export(self.pre.engine(), name)
            .context("export not found")?;
        let types::ComponentItem::ComponentFunc(ty) = ty else {
            bail!("export is not a function")
        };
        self.get_utxo_main_typed(utxo, name, ty)
    }

    /// Iterate over exported UTXO `main fn`s along with their names
    #[instrument(level = "trace", skip_all)]
    pub fn utxo_mains<'a>(
        &'a self,
        utxo: &'a UtxoExport,
    ) -> impl Iterator<Item = (&'a str, wasmtime::Result<UtxoMainExport>)> {
        utxo.instance_ty.exports(self.pre.engine()).filter_map(
            move |(name, types::ComponentExtern { ty, .. })| match ty {
                types::ComponentItem::ComponentFunc(ty) if name.starts_with("[static]") => {
                    Some((name, self.get_utxo_main_typed(utxo, name, ty)))
                }
                _ => None,
            },
        )
    }

    #[instrument(level = "trace", skip_all)]
    fn get_utxo_method_typed(
        &self,
        utxo: &UtxoExport,
        name: &str,
        ty: types::ComponentFunc,
    ) -> wasmtime::Result<MethodExport> {
        let idx = self
            .pre
            .component()
            .get_export_index(Some(&utxo.instance_idx), name)
            .context("export not found")?;
        let Some((_, Type::Borrow(resource_ty))) = ty.params().next() else {
            bail!("function does not take borrowed resource type as first parameter");
        };
        if resource_ty != utxo.resource_ty {
            bail!("resource type does not match UTXO resource type");
        }
        Ok(MethodExport { ty, idx })
    }

    /// Get a method of an exported UTXO by name
    #[instrument(level = "trace", skip_all)]
    pub fn get_utxo_method(&self, utxo: &UtxoExport, name: &str) -> wasmtime::Result<MethodExport> {
        let types::ComponentExtern { ty, .. } = utxo
            .instance_ty
            .get_export(self.pre.engine(), name)
            .context("export not found")?;
        let types::ComponentItem::ComponentFunc(ty) = ty else {
            bail!("export is not a function")
        };
        self.get_utxo_method_typed(utxo, name, ty)
    }

    /// Iterate over exported UTXO methods along with their names
    #[instrument(level = "trace", skip_all)]
    pub fn utxo_methods<'a>(
        &'a self,
        utxo: &'a UtxoExport,
    ) -> impl Iterator<Item = (&'a str, wasmtime::Result<MethodExport>)> {
        utxo.instance_ty.exports(self.pre.engine()).filter_map(
            move |(name, types::ComponentExtern { ty, .. })| match ty {
                types::ComponentItem::ComponentFunc(ty) if name.starts_with("[method]") => {
                    Some((name, self.get_utxo_method_typed(utxo, name, ty)))
                }
                _ => None,
            },
        )
    }

    #[instrument(level = "trace", skip_all)]
    fn get_token_mint_typed(
        &self,
        token: &TokenExport,
        name: &str,
        ty: types::ComponentFunc,
    ) -> wasmtime::Result<TokenMintExport> {
        let idx = self
            .pre
            .component()
            .get_export_index(Some(&token.instance_idx), name)
            .context("export not found")?;
        let (Some(Type::Own(resource_ty)), None) = ({
            let mut results = ty.results();
            (results.next(), results.next())
        }) else {
            bail!("function does not return a single resource value")
        };
        if resource_ty != token.resource_ty {
            bail!("function return value does not match token resource type");
        }
        ensure_mint_or_burn(&ty, resource_ty)?;
        Ok(TokenMintExport { ty, idx })
    }

    /// Get a `mint fn` of an exported token by name
    #[instrument(level = "trace", skip_all)]
    pub fn get_token_mint(
        &self,
        token: &TokenExport,
        name: &str,
    ) -> wasmtime::Result<TokenMintExport> {
        let types::ComponentExtern { ty, .. } = token
            .instance_ty
            .get_export(self.pre.engine(), name)
            .context("export not found")?;
        let types::ComponentItem::ComponentFunc(ty) = ty else {
            bail!("export is not a function")
        };
        self.get_token_mint_typed(token, name, ty)
    }

    /// Iterate over exported token `mint fn`s along with their names
    #[instrument(level = "trace", skip_all)]
    pub fn token_mints<'a>(
        &'a self,
        token: &'a TokenExport,
    ) -> impl Iterator<Item = (&'a str, wasmtime::Result<TokenMintExport>)> {
        token.instance_ty.exports(self.pre.engine()).filter_map(
            move |(name, types::ComponentExtern { ty, .. })| match ty {
                types::ComponentItem::ComponentFunc(ty) if name.starts_with("[static]") => {
                    let Type::Own(resource_ty) = ty.results().next()? else {
                        return None;
                    };
                    if resource_ty != token.resource_ty {
                        return None;
                    }
                    Some((name, self.get_token_mint_typed(token, name, ty)))
                }
                _ => None,
            },
        )
    }

    #[instrument(level = "trace", skip_all)]
    fn get_token_burn_typed(
        &self,
        token: &TokenExport,
        name: &str,
        ty: types::ComponentFunc,
    ) -> wasmtime::Result<TokenBurnExport> {
        let idx = self
            .pre
            .component()
            .get_export_index(Some(&token.instance_idx), name)
            .context("export not found")?;
        let Some((_, Type::Own(resource_ty))) = ty.params().next() else {
            bail!("function does not take owned resource type as the first parameter");
        };
        if resource_ty != token.resource_ty {
            bail!("resource type does not match token resource type");
        }
        ensure_mint_or_burn(&ty, resource_ty)?;
        Ok(TokenBurnExport { ty, idx })
    }

    /// Get a `burn fn` of an exported token by name
    #[instrument(level = "trace", skip_all)]
    pub fn get_token_burn(
        &self,
        token: &TokenExport,
        name: &str,
    ) -> wasmtime::Result<TokenBurnExport> {
        let types::ComponentExtern { ty, .. } = token
            .instance_ty
            .get_export(self.pre.engine(), name)
            .context("export not found")?;
        let types::ComponentItem::ComponentFunc(ty) = ty else {
            bail!("export is not a function")
        };
        self.get_token_burn_typed(token, name, ty)
    }

    /// Iterate over exported token `burn fn`s along with their names
    #[instrument(level = "trace", skip_all)]
    pub fn token_burns<'a>(
        &'a self,
        token: &'a TokenExport,
    ) -> impl Iterator<Item = (&'a str, wasmtime::Result<TokenBurnExport>)> {
        token.instance_ty.exports(self.pre.engine()).filter_map(
            move |(name, types::ComponentExtern { ty, .. })| match ty {
                types::ComponentItem::ComponentFunc(ty) if name.starts_with("[static]") => {
                    let (.., Type::Own(resource_ty)) = ty.params().next()? else {
                        return None;
                    };
                    if resource_ty != token.resource_ty {
                        return None;
                    }
                    Some((name, self.get_token_burn_typed(token, name, ty)))
                }
                _ => None,
            },
        )
    }

    #[instrument(level = "trace", skip_all)]
    fn get_coordination_script_typed(
        &self,
        name: &str,
        ty: types::ComponentFunc,
    ) -> wasmtime::Result<CoordinationScriptExport> {
        let idx = self
            .pre
            .component()
            .get_export_index(None, name)
            .context("export not found")?;
        let params = ty
            .params()
            .map(|(name, ty)| {
                ScriptValueType::new::<T>(ty)
                    .with_context(|| format!("unsupported parameter `{name}`"))
            })
            .collect::<wasmtime::Result<_>>()?;
        let results = ty
            .results()
            .map(|ty| ScriptValueType::new::<T>(ty).context("unsupported result"))
            .collect::<wasmtime::Result<_>>()?;
        Ok(CoordinationScriptExport {
            ty,
            idx,
            name: name.into(),
            params,
            results,
        })
    }

    /// Get an exported coordination script by name
    #[instrument(level = "trace", skip_all)]
    pub fn get_coordination_script(
        &self,
        name: &str,
    ) -> wasmtime::Result<CoordinationScriptExport> {
        let types::ComponentExtern { ty, .. } = self
            .ty
            .get_export(self.pre.engine(), name)
            .with_context(|| {
                let mut all = String::new();
                let exports = self.ty.exports(self.pre.engine());
                for (name, _) in exports {
                    use std::fmt::Write;
                    if !all.is_empty() {
                        all.push_str(", ");
                    }
                    _ = write!(all, "`{}`", name);
                }
                format!("`{name}` not found in [{all}]")
            })
            .context("export not found")?;
        let types::ComponentItem::ComponentFunc(ty) = ty else {
            bail!("export `{name}` is not a function")
        };
        self.get_coordination_script_typed(name, ty)
    }

    /// Iterate over names of exported coordination scripts
    #[instrument(level = "trace", skip_all)]
    pub fn coordination_script_names(&self) -> impl Iterator<Item = &str> {
        let engine = self.pre.engine();
        self.ty
            .exports(engine)
            .filter_map(|(name, types::ComponentExtern { ty, .. })| match ty {
                types::ComponentItem::ComponentFunc(..) => Some(name),
                _ => None,
            })
    }

    /// Iterate over exported coordination scripts along with their names
    #[instrument(level = "trace", skip_all)]
    pub fn coordination_scripts(
        &self,
    ) -> impl Iterator<Item = (&str, wasmtime::Result<CoordinationScriptExport>)> {
        let engine = self.pre.engine();
        self.ty
            .exports(engine)
            .filter_map(|(name, types::ComponentExtern { ty, .. })| match ty {
                types::ComponentItem::ComponentFunc(ty) => {
                    Some((name, self.get_coordination_script_typed(name, ty)))
                }
                _ => None,
            })
    }

    /// Instantiate the contract
    #[instrument(level = "trace", skip_all)]
    pub async fn instantiate(
        &self,
        store: impl AsContextMut<Data = T>,
    ) -> wasmtime::Result<ContractInstance> {
        debug!("instantiating component");
        let instance = self
            .pre
            .instantiate_async(store)
            .await
            .context("failed to instantiate component")?;
        Ok(ContractInstance {
            component: self.pre.component().clone(),
            utxo_active: Arc::default(),
            ty: self.ty.clone(),
            instance,
            external_id: Arc::clone(&self.external_id),
        })
    }
}

/// Single instantiation of a [Contract]
#[derive(Debug, Clone)]
pub struct ContractInstance {
    // Cloning or upcasting a handle must not create a new invocation slot.
    utxo_active: Arc<AtomicBool>,
    component: Component,
    ty: types::Component,
    instance: Instance,
    external_id: Arc<str>,
}

struct UtxoInvocation<'a>(&'a AtomicBool);

impl<'a> UtxoInvocation<'a> {
    fn enter(active: &'a AtomicBool) -> wasmtime::Result<Self> {
        ensure!(!active.swap(true, Ordering::Relaxed), "UTXO method reentry");
        Ok(Self(active))
    }
}

impl Drop for UtxoInvocation<'_> {
    fn drop(&mut self) {
        self.0.store(false, Ordering::Relaxed);
    }
}

impl ContractInstance {
    #[must_use]
    pub fn component(&self) -> &Component {
        &self.component
    }

    #[must_use]
    pub fn instance(&self) -> Instance {
        self.instance
    }

    #[instrument(level = "trace", skip_all)]
    async fn call_constructor(
        &self,
        store: impl AsContextMut<Data: Host>,
        kind: CallKind,
        name: impl ExportLookup,
        params: impl AsRef<[Val]>,
    ) -> wasmtime::Result<ResourceAny> {
        let mut results = [Val::Bool(false)];
        call_func(store, &self, kind, name, params, &mut results).await?;
        let [Val::Resource(resource)] = results else {
            bail!("invalid return value")
        };
        Ok(resource)
    }

    #[instrument(level = "trace", skip_all)]
    async fn construct_utxo<T>(
        &self,
        store: impl AsContextMut<Data: Host>,
        instance_idx: ComponentExportIndex,
        instance_name: Arc<str>,
        name: impl ExportLookup,
        params: impl AsRef<[Val]>,
        UtxoContext { cx, ended, .. }: UtxoContext<T>,
    ) -> wasmtime::Result<Utxo<T>> {
        let resource = self
            .call_constructor(store, CallKind::UtxoMethod, name, params)
            .await?;
        Ok(Utxo {
            instance: self.clone(),
            instance_idx,
            instance_name,
            external_id: Arc::clone(&self.external_id),
            resource,
            cx,
            ended,
            tokens: Arc::default(),
        })
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn call_utxo_main<T: Host>(
        &self,
        mut store: impl AsContextMut<Data = T>,
        UtxoExport {
            instance_idx,
            instance_name,
            ..
        }: &UtxoExport,
        UtxoMainExport { idx, .. }: &UtxoMainExport,
        cx: UtxoContext<T::UtxoContext>,
        params: impl IntoIterator<Item = Val>,
    ) -> wasmtime::Result<Utxo<T::UtxoContext>> {
        let mut store = store.as_context_mut();
        let cx_res = store.data_mut().table().push(cx.clone())?;
        let cx_res = cx_res.try_into_resource_any(&mut store)?;
        let params: Vec<_> = iter::once(Val::Resource(cx_res)).chain(params).collect();
        self.construct_utxo(
            store,
            *instance_idx,
            Arc::clone(instance_name),
            idx,
            params,
            cx,
        )
        .await
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn load_utxo<T: Host>(
        &self,
        mut store: impl AsContextMut<Data = T>,
        UtxoExport {
            instance_idx,
            instance_name,
            ..
        }: &UtxoExport,
        StorageExport { set, .. }: &StorageExport,
        cx: UtxoContext<T::UtxoContext>,
        storage: Val,
    ) -> wasmtime::Result<Utxo<T::UtxoContext>> {
        let mut store = store.as_context_mut();
        let cx_res = store.data_mut().table().push(cx.clone())?;
        let cx_res = cx_res.try_into_resource_any(&mut store)?;
        self.construct_utxo(
            store,
            *instance_idx,
            Arc::clone(instance_name),
            set,
            [Val::Resource(cx_res), storage],
            cx,
        )
        .await
    }

    #[instrument(level = "trace", skip_all)]
    async fn construct_token(
        &self,
        store: impl AsContextMut<Data: Host>,
        instance_idx: ComponentExportIndex,
        instance_name: Arc<str>,
        name: impl ExportLookup,
        params: impl AsRef<[Val]>,
    ) -> wasmtime::Result<Token> {
        let resource = self
            .call_constructor(store, CallKind::TokenMethod, name, params)
            .await?;
        Ok(Token {
            instance: self.clone(),
            instance_idx,
            instance_name,
            external_id: Arc::clone(&self.external_id),
            resource,
        })
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn call_token_mint(
        &self,
        store: impl AsContextMut<Data: Host>,
        TokenExport {
            instance_idx,
            instance_name,
            ..
        }: &TokenExport,
        TokenMintExport { idx, .. }: &TokenMintExport,
        params: impl AsRef<[Val]>,
    ) -> wasmtime::Result<Token> {
        self.construct_token(store, *instance_idx, Arc::clone(instance_name), idx, params)
            .await
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn load_token(
        &self,
        store: impl AsContextMut<Data: Host>,
        TokenExport {
            instance_idx,
            instance_name,
            ..
        }: &TokenExport,
        StorageExport { set, .. }: &StorageExport,
        fields: impl Into<Vec<(String, Val)>>,
    ) -> wasmtime::Result<Token> {
        self.construct_token(
            store,
            *instance_idx,
            Arc::clone(instance_name),
            set,
            [Val::Record(fields.into())],
        )
        .await
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn get_coordination_script(
        &self,
        store: impl AsContextMut<Data: Host>,
        CoordinationScriptExport { idx, .. }: &CoordinationScriptExport,
    ) -> wasmtime::Result<Func> {
        get_func(store, &self.instance, idx)
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn call_coordination_script(
        &self,
        store: impl AsContextMut<Data: Host>,
        CoordinationScriptExport { idx, .. }: &CoordinationScriptExport,
        params: impl AsRef<[Val]>,
        results: impl AsMut<[Val]>,
    ) -> wasmtime::Result<()> {
        call_func(
            store,
            &self,
            CallKind::CoordinationScript,
            idx,
            params,
            results,
        )
        .await
    }
}

#[derive(Clone, Debug)]
pub struct StorageExport {
    ty: types::Record,
    get: ComponentExportIndex,
    set: ComponentExportIndex,
}

impl StorageExport {
    #[must_use]
    pub fn ty(&self) -> &types::Record {
        &self.ty
    }
}

#[derive(Clone, Debug)]
pub struct UtxoExport {
    resource_ty: ResourceType,
    instance_ty: types::ComponentInstance,
    instance_idx: ComponentExportIndex,
    instance_name: Arc<str>,
    storage: Option<StorageExport>,
}

impl UtxoExport {
    #[must_use]
    pub fn storage(&self) -> Option<&StorageExport> {
        self.storage.as_ref()
    }
}

#[derive(Clone, Debug)]
pub struct TokenExport {
    resource_ty: ResourceType,
    instance_ty: types::ComponentInstance,
    instance_idx: ComponentExportIndex,
    instance_name: Arc<str>,
    storage: StorageExport,
    attach: ComponentExportIndex,
    detach: ComponentExportIndex,
}

impl TokenExport {
    #[must_use]
    pub fn storage(&self) -> &StorageExport {
        &self.storage
    }
}

#[derive(Clone, Debug)]
pub struct UtxoMainExport {
    ty: types::ComponentFunc,
    idx: ComponentExportIndex,
}

impl UtxoMainExport {
    #[must_use]
    pub fn ty(&self) -> &types::ComponentFunc {
        &self.ty
    }
}

#[derive(Clone, Debug)]
pub struct TokenMintExport {
    ty: types::ComponentFunc,
    idx: ComponentExportIndex,
}

impl TokenMintExport {
    #[must_use]
    pub fn ty(&self) -> &types::ComponentFunc {
        &self.ty
    }
}

#[derive(Clone, Debug)]
pub struct TokenBurnExport {
    ty: types::ComponentFunc,
    idx: ComponentExportIndex,
}

impl TokenBurnExport {
    #[must_use]
    pub fn ty(&self) -> &types::ComponentFunc {
        &self.ty
    }
}

#[derive(Clone, Debug)]
pub struct MethodExport {
    ty: types::ComponentFunc,
    idx: ComponentExportIndex,
}

impl MethodExport {
    #[must_use]
    pub fn ty(&self) -> &types::ComponentFunc {
        &self.ty
    }
}

/// Type of a value a coordination script takes or returns.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ScriptValueType {
    Bool,
    S8,
    U8,
    S16,
    U16,
    S32,
    U32,
    S64,
    U64,
    Record(Vec<(Box<str>, ScriptValueType)>),
    Tuple(Vec<ScriptValueType>),
    Variant(Vec<(Box<str>, Option<ScriptValueType>)>),
    Option(Box<ScriptValueType>),
    Result {
        ok: Option<Box<ScriptValueType>>,
        err: Option<Box<ScriptValueType>>,
    },
    /// An owned UTXO handle.
    Utxo,
    /// An owned token handle.
    Token,
}

impl ScriptValueType {
    fn new<T: Host>(ty: Type) -> wasmtime::Result<Self> {
        match ty {
            Type::Bool => Ok(Self::Bool),
            Type::S8 => Ok(Self::S8),
            Type::U8 => Ok(Self::U8),
            Type::S16 => Ok(Self::S16),
            Type::U16 => Ok(Self::U16),
            Type::S32 => Ok(Self::S32),
            Type::U32 => Ok(Self::U32),
            Type::S64 => Ok(Self::S64),
            Type::U64 => Ok(Self::U64),
            Type::Record(ty) => {
                let fields = ty
                    .fields()
                    .map(|field| {
                        let ty = Self::new::<T>(field.ty)
                            .with_context(|| format!("unsupported field `{}`", field.name))?;
                        Ok((field.name.into(), ty))
                    })
                    .collect::<wasmtime::Result<_>>()?;
                Ok(Self::Record(fields))
            }
            Type::Tuple(ty) => {
                let types = ty
                    .types()
                    .enumerate()
                    .map(|(i, ty)| {
                        Self::new::<T>(ty).with_context(|| format!("unsupported element {i}"))
                    })
                    .collect::<wasmtime::Result<_>>()?;
                Ok(Self::Tuple(types))
            }
            Type::Variant(ty) => {
                let cases = ty
                    .cases()
                    .map(|case| {
                        let ty = case
                            .ty
                            .map(Self::new::<T>)
                            .transpose()
                            .with_context(|| format!("unsupported case `{}`", case.name))?;
                        Ok((case.name.into(), ty))
                    })
                    .collect::<wasmtime::Result<_>>()?;
                Ok(Self::Variant(cases))
            }
            Type::Option(ty) => {
                let ty = Self::new::<T>(ty.ty()).context("unsupported case `some`")?;
                Ok(Self::Option(Box::new(ty)))
            }
            Type::Result(ty) => {
                let ok = ty
                    .ok()
                    .map(Self::new::<T>)
                    .transpose()
                    .context("unsupported case `ok`")?;
                let err = ty
                    .err()
                    .map(Self::new::<T>)
                    .transpose()
                    .context("unsupported case `err`")?;
                Ok(Self::Result {
                    ok: ok.map(Box::new),
                    err: err.map(Box::new),
                })
            }
            Type::Own(ty) if ty == ResourceType::host::<Utxo<T::UtxoContext>>() => Ok(Self::Utxo),
            Type::Own(ty) if ty == ResourceType::host::<Token>() => Ok(Self::Token),
            Type::Own(..) => bail!("resource is neither a UTXO nor a token"),
            Type::Borrow(..) => bail!("script handles must be owned"),
            Type::Float32 => bail!("unsupported type `f32`"),
            Type::Float64 => bail!("unsupported type `f64`"),
            Type::Char => bail!("unsupported type `char`"),
            Type::String => bail!("unsupported type `string`"),
            Type::List(..) | Type::FixedLengthList(..) => bail!("unsupported type `list`"),
            Type::Map(..) => bail!("unsupported type `map`"),
            Type::Enum(..) => bail!("unsupported type `enum`"),
            Type::Flags(..) => bail!("unsupported type `flags`"),
            Type::Future(..) => bail!("unsupported type `future`"),
            Type::Stream(..) => bail!("unsupported type `stream`"),
            Type::ErrorContext => bail!("unsupported type `error-context`"),
        }
    }

    /// Whether this is or contains a UTXO or token handle.
    #[must_use]
    pub fn has_handles(&self) -> bool {
        match self {
            Self::Utxo | Self::Token => true,
            Self::Record(fields) => fields.iter().any(|(.., ty)| ty.has_handles()),
            Self::Tuple(types) => types.iter().any(Self::has_handles),
            Self::Variant(cases) => cases.iter().flat_map(|(.., ty)| ty).any(Self::has_handles),
            Self::Option(ty) => ty.has_handles(),
            Self::Result { ok, err } => ok.iter().chain(err).any(|ty| ty.has_handles()),
            Self::Bool
            | Self::S8
            | Self::U8
            | Self::S16
            | Self::U16
            | Self::S32
            | Self::U32
            | Self::S64
            | Self::U64 => false,
        }
    }
}

#[derive(Clone, Debug)]
pub struct CoordinationScriptExport {
    ty: types::ComponentFunc,
    idx: ComponentExportIndex,
    name: Arc<str>,
    params: Arc<[ScriptValueType]>,
    results: Arc<[ScriptValueType]>,
}

impl CoordinationScriptExport {
    #[must_use]
    pub fn ty(&self) -> &types::ComponentFunc {
        &self.ty
    }

    #[must_use]
    pub fn name(&self) -> &Arc<str> {
        &self.name
    }

    /// Types of the parameters, in the order of [`Self::ty`].
    #[must_use]
    pub fn params(&self) -> &[ScriptValueType] {
        &self.params
    }

    /// Types of the results, in the order of [`Self::ty`].
    #[must_use]
    pub fn results(&self) -> &[ScriptValueType] {
        &self.results
    }
}

/// The `utxo-context` resource: the host's context `T` of a UTXO and the ID of its coroutine.
#[derive(Debug, Clone)]
pub struct UtxoContext<T> {
    seed: [u8; 32],
    index: u32,
    cx: T,
    ended: Arc<AtomicBool>,
}

impl<T> UtxoContext<T> {
    /// The context `cx` of a UTXO of the coroutine with the ID of `seed` and `index`.
    pub fn new(seed: [u8; 32], index: u32, cx: T) -> Self {
        Self {
            seed,
            index,
            cx,
            ended: Arc::default(),
        }
    }
}

impl<T> Deref for UtxoContext<T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        &self.cx
    }
}

#[derive(Debug, Clone)]
pub struct Utxo<T> {
    instance: ContractInstance,
    instance_idx: ComponentExportIndex,
    instance_name: Arc<str>,
    external_id: Arc<str>,
    resource: ResourceAny,
    cx: T,
    ended: Arc<AtomicBool>,
    /// Attached tokens, most recently attached last, shared by every handle to the UTXO.
    tokens: Arc<std::sync::Mutex<Vec<Token>>>,
}

impl<T> Utxo<T> {
    /// Name of the UTXO instance exported by its contract
    #[must_use]
    pub fn instance_name(&self) -> &Arc<str> {
        &self.instance_name
    }

    /// `external-id` the UTXO's contract was compiled with
    #[must_use]
    pub fn external_id(&self) -> &Arc<str> {
        &self.external_id
    }

    #[must_use]
    pub fn instance(&self) -> Instance {
        self.instance.instance
    }

    #[must_use]
    pub fn resource(&self) -> ResourceAny {
        self.resource
    }

    #[must_use]
    pub fn context(&self) -> &T {
        &self.cx
    }

    /// Whether the UTXO's `main fn` has returned, dropping its `utxo-context`.
    #[must_use]
    pub fn has_ended(&self) -> bool {
        self.ended.load(Ordering::Relaxed)
    }

    /// Tokens attached to the UTXO, most recently attached last.
    pub fn tokens(&self) -> wasmtime::Result<Vec<Token>> {
        let tokens = self.tokens.lock().map_err(|err| format_err!("{err}"))?;
        Ok(tokens.clone())
    }

    /// Add a token that is already attached to the UTXO at the end of [`Self::tokens`], without
    /// calling its `attach` hook.
    pub fn push_token(&self, token: Token) -> wasmtime::Result<()> {
        let mut tokens = self.tokens.lock().map_err(|err| format_err!("{err}"))?;
        tokens.push(token);
        Ok(())
    }

    pub fn storage(&self, export: &StorageExport) -> Storage {
        Storage {
            instance: self.instance.clone(),
            resource: self.resource,
            get: export.get,
        }
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn call_method(
        &self,
        store: impl AsContextMut<Data: Host>,
        MethodExport { idx, .. }: &MethodExport,
        params: impl AsRef<[Val]>,
        results: impl AsMut<[Val]>,
    ) -> wasmtime::Result<()> {
        call_func(
            store,
            &self.instance,
            CallKind::UtxoMethod,
            idx,
            &params,
            results,
        )
        .await
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn drop(self, mut store: impl AsContextMut<Data: Send>) -> wasmtime::Result<T> {
        self.resource.resource_drop_async(&mut store).await?;
        Ok(self.cx)
    }
}

#[derive(Debug, Clone)]
pub struct Token {
    instance: ContractInstance,
    instance_idx: ComponentExportIndex,
    instance_name: Arc<str>,
    external_id: Arc<str>,
    resource: ResourceAny,
}

impl Token {
    /// Name of the token instance exported by its contract
    #[must_use]
    pub fn instance_name(&self) -> &Arc<str> {
        &self.instance_name
    }

    /// `external-id` the token's contract was compiled with
    #[must_use]
    pub fn external_id(&self) -> &Arc<str> {
        &self.external_id
    }

    #[must_use]
    pub fn instance(&self) -> Instance {
        self.instance.instance
    }

    #[must_use]
    pub fn resource(&self) -> ResourceAny {
        self.resource
    }

    /// Token export of the contract instance that created the token.
    #[instrument(level = "trace", skip_all)]
    pub fn export<T: Host>(&self) -> wasmtime::Result<TokenExport> {
        let types::ComponentExtern { ty, .. } = self
            .instance
            .ty
            .get_export(self.instance.component.engine(), &self.instance_name)
            .context("export not found")?;
        let types::ComponentItem::ComponentInstance(ty) = ty else {
            bail!("export is not an instance")
        };
        Contract::<T>::get_token_typed(&self.instance.component, &self.instance_name, ty)
    }

    pub fn storage(&self, export: &StorageExport) -> Storage {
        Storage {
            instance: self.instance.clone(),
            resource: self.resource,
            get: export.get,
        }
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn call_burn(
        self,
        store: impl AsContextMut<Data: Host>,
        TokenBurnExport { idx, .. }: &TokenBurnExport,
        params: impl IntoIterator<Item = Val>,
        results: impl AsMut<[Val]>,
    ) -> wasmtime::Result<()> {
        let params = iter::once(Val::Resource(self.resource))
            .chain(params)
            .collect::<Vec<_>>();
        call_func(
            store,
            &self.instance,
            CallKind::TokenMethod,
            idx,
            params,
            results,
        )
        .await
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn call_attach(
        &self,
        store: impl AsContextMut<Data: Host>,
        TokenExport { attach, .. }: &TokenExport,
        utxo: ResourceAny,
    ) -> wasmtime::Result<()> {
        call_func(
            store,
            &self.instance,
            CallKind::TokenMethod,
            attach,
            &[Val::Resource(self.resource), Val::Resource(utxo)],
            &mut [],
        )
        .await
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn call_detach(
        &self,
        store: impl AsContextMut<Data: Host>,
        TokenExport { detach, .. }: &TokenExport,
        utxo: ResourceAny,
    ) -> wasmtime::Result<()> {
        call_func(
            store,
            &self.instance,
            CallKind::TokenMethod,
            detach,
            &[Val::Resource(self.resource), Val::Resource(utxo)],
            &mut [],
        )
        .await
    }

    #[instrument(level = "trace", skip_all)]
    pub async fn drop(self, mut store: impl AsContextMut<Data: Send>) -> wasmtime::Result<()> {
        self.resource.resource_drop_async(&mut store).await?;
        Ok(())
    }
}

#[derive(Clone, Debug)]
pub struct Storage {
    instance: ContractInstance,
    resource: ResourceAny,
    get: ComponentExportIndex,
}

impl Storage {
    #[instrument(level = "trace", skip_all)]
    pub async fn call_get(
        &self,
        store: impl AsContextMut<Data: Host>,
    ) -> wasmtime::Result<Vec<(String, Val)>> {
        let mut results = [Val::Bool(false); 1];
        call_func(
            store,
            &self.instance,
            CallKind::Storage,
            self.get,
            &[Val::Resource(self.resource)],
            &mut results,
        )
        .await?;
        let [Val::Record(vs)] = results else {
            bail!("invalid return value")
        };
        Ok(vs)
    }
}
