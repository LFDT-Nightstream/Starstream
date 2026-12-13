//! Wasmtime 51 comparator for Core Wasm + Component Model `.wast` scripts.

use std::collections::{BTreeMap, HashMap};
use std::sync::{Arc, Mutex};

use wasmtime::component::types::{ComponentExtern, ComponentItem};
use wasmtime::component::{
    Component, ComponentExportIndex, Linker as CompLinker, LinkerInstance, Val as CompVal,
};
use wasmtime::error::Context;
use wasmtime::{
    Config, Engine, ExternRef, Linker as CoreLinker, Module, Result, Store, Val as CoreVal, bail,
    format_err,
};
use wast::component::WastVal;
use wast::core::{HeapType, WastArgCore, WastRetCore};
use wast::parser::{self, ParseBuffer};
use wast::{QuoteWat, Wast, WastArg, WastDirective, WastExecute, WastInvoke, WastRet, Wat};

use crate::kfmt::{KCompVal, KCoreVal, KResultItem, format_result_list};
use crate::protocol::Answer;

enum ActiveInst {
    Core(wasmtime::Instance),
    Component(usize),
}

struct CompSlot {
    component: Component,
    store: Arc<Mutex<Store<()>>>,
    inst: wasmtime::component::Instance,
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct ActualResult {
    k: KResultItem,
    /// When `k` is a non-null `ExternRef`, carries the WAST host ID from
    /// `(ref.extern N)` so `assert_return` verifies exact externref identity
    /// while `<results>` still normalizes to `# externref ( 0 )`.
    externref_id: Option<u32>,
}

pub fn run(source: &str, component_model_implements: bool, refused_end: &str) -> Answer {
    let buf = match ParseBuffer::new(source) {
        Ok(b) => b,
        Err(e) => return Answer::parse_rejected(format!("wast lex error: {e}")),
    };
    let wast = match parser::parse::<Wast<'_>>(&buf) {
        Ok(w) => w,
        Err(e) => return Answer::parse_rejected(format!("wast parse error: {e}")),
    };

    match execute_script(wast, component_model_implements) {
        Ok(results) => Answer::final_results(format_result_list(&results)),
        Err(e) => Answer::refused(refused_end, format!("{e:#}")),
    }
}

fn make_engine(component_model_implements: bool) -> Result<Engine> {
    let mut cfg = Config::new();
    cfg.wasm_tail_call(true)
        .wasm_component_model(true)
        .wasm_component_model_implements(component_model_implements)
        .wasm_multi_value(true)
        .wasm_bulk_memory(true);
    Engine::new(&cfg)
}

fn execute_script(wast: Wast<'_>, component_model_implements: bool) -> Result<Vec<KResultItem>> {
    let engine = make_engine(component_model_implements)?;
    let mut core_store = Store::new(&engine, ());
    let mut core_linker: CoreLinker<()> = CoreLinker::new(&engine);
    let mut registered_core = BTreeMap::new();
    let mut comp_linker: CompLinker<()> = CompLinker::new(&engine);

    let mut comp_slots: Vec<CompSlot> = Vec::new();
    let mut registered_comps: BTreeMap<String, usize> = BTreeMap::new();
    let mut active: Option<ActiveInst> = None;
    let mut named: HashMap<String, ActiveInst> = HashMap::new();
    let mut all_results: Vec<KResultItem> = Vec::new();

    for directive in wast.directives {
        match directive {
            WastDirective::Module(mut qwat) => {
                let is_comp = matches!(
                    qwat,
                    QuoteWat::Wat(Wat::Component(_)) | QuoteWat::QuoteComponent(..)
                );
                let id = qwat.name().map(|id| id.name().to_owned());
                let bytes = qwat.encode().context("failed to encode wat/component")?;

                if is_comp {
                    let comp = Component::new(&engine, &bytes)
                        .context("component compilation/validation failed")?;
                    let mut store = Store::new(&engine, ());
                    let inst = comp_linker
                        .instantiate(&mut store, &comp)
                        .context("component instantiation failed")?;
                    let slot_idx = comp_slots.len();
                    comp_slots.push(CompSlot {
                        component: comp,
                        store: Arc::new(Mutex::new(store)),
                        inst,
                    });
                    if let Some(name) = id {
                        named.insert(name, ActiveInst::Component(slot_idx));
                    }
                    active = Some(ActiveInst::Component(slot_idx));
                } else {
                    let module = Module::new(&engine, &bytes)
                        .context("core module compilation/validation failed")?;
                    let inst = core_linker
                        .instantiate(&mut core_store, &module)
                        .context("core module instantiation failed")?;
                    if let Some(name) = id {
                        named.insert(name, ActiveInst::Core(inst));
                    }
                    active = Some(ActiveInst::Core(inst));
                }
            }

            WastDirective::Register { name, module, .. } => {
                let target = resolve_inst(&active, &named, module.map(|id| id.name()))?;
                match target {
                    ActiveInst::Core(inst) => {
                        if registered_core.insert(name, *inst).is_some() {
                            // A registration replaces the whole namespace, including
                            // exports absent from the replacement instance.
                            core_linker = CoreLinker::new(&engine);
                            for (&key, &instance) in &registered_core {
                                core_linker.instance(&mut core_store, key, instance)?;
                            }
                        } else {
                            core_linker.instance(&mut core_store, name, *inst)?;
                        }
                    }
                    ActiveInst::Component(slot_idx) => {
                        let slot_idx = *slot_idx;
                        if registered_comps.insert(name.to_owned(), slot_idx).is_some() {
                            // Rebuild the component linker when shadowing an existing
                            // registration so stale exports from the previous component
                            // cannot leak through.
                            comp_linker = CompLinker::new(&engine);
                            for (reg_name, &reg_idx) in &registered_comps {
                                register_component(
                                    &engine,
                                    &mut comp_linker,
                                    reg_name,
                                    &comp_slots[reg_idx],
                                )
                                .with_context(|| {
                                    format!("failed to register component `{reg_name}`")
                                })?;
                            }
                        } else {
                            register_component(
                                &engine,
                                &mut comp_linker,
                                name,
                                &comp_slots[slot_idx],
                            )
                            .with_context(|| format!("failed to register component `{name}`"))?;
                        }
                    }
                }
            }

            WastDirective::Invoke(inv) => {
                let vals = run_invoke(&active, &named, &mut core_store, &comp_slots, &inv, false)?;
                all_results.extend(vals.into_iter().map(|v| v.k));
            }

            WastDirective::AssertReturn {
                exec,
                results: expected,
                ..
            } => {
                let actual = run_execute(
                    &engine,
                    &core_linker,
                    &comp_linker,
                    &active,
                    &named,
                    &mut core_store,
                    &comp_slots,
                    exec,
                )?;
                check_results(&actual, &expected)?;
                all_results.extend(actual.into_iter().map(|v| v.k));
            }

            WastDirective::AssertTrap {
                exec: WastExecute::Invoke(inv),
                ..
            } => {
                run_invoke(&active, &named, &mut core_store, &comp_slots, &inv, true)?;
            }
            WastDirective::AssertTrap { exec, .. } => {
                let outcome = run_execute(
                    &engine,
                    &core_linker,
                    &comp_linker,
                    &active,
                    &named,
                    &mut core_store,
                    &comp_slots,
                    exec,
                );
                match outcome {
                    Err(e) if e.downcast_ref::<wasmtime::Trap>().is_some() => {}
                    Err(e) => return Err(e),
                    Ok(_) => bail!("assert_trap expected a trap, but execution succeeded"),
                }
            }

            other => {
                bail!("unsupported WAST directive in wasmtime comparator: {other:?}");
            }
        }
    }

    Ok(all_results)
}

fn register_component(
    engine: &Engine,
    comp_linker: &mut CompLinker<()>,
    name: &str,
    slot: &CompSlot,
) -> Result<()> {
    let comp_ty = slot.component.component_type();
    let mut linker_inst = comp_linker
        .instance(name)
        .with_context(|| format!("failed to create linker instance `{name}`"))?;
    let mut guard = slot
        .store
        .try_lock()
        .map_err(|_| format_err!("registered component store is currently locked"))?;
    register_component_exports(
        engine,
        &mut guard,
        &slot.store,
        &slot.inst,
        None,
        comp_ty.exports(engine),
        &mut linker_inst,
    )
}

fn register_component_exports<'a>(
    engine: &'a Engine,
    store: &mut Store<()>,
    store_arc: &Arc<Mutex<Store<()>>>,
    inst: &wasmtime::component::Instance,
    parent_export: Option<&ComponentExportIndex>,
    exports: impl Iterator<Item = (&'a str, ComponentExtern<'a>)>,
    linker_inst: &mut LinkerInstance<'_, ()>,
) -> Result<()> {
    for (export_name, ext) in exports {
        match ext.ty {
            ComponentItem::ComponentFunc(_) => {
                let export_idx = inst
                    .get_export_index(&mut *store, parent_export, export_name)
                    .ok_or_else(|| {
                        format_err!("component export func `{export_name}` not found")
                    })?;
                let func = inst
                    .get_func(&mut *store, export_idx)
                    .ok_or_else(|| format_err!("component export `{export_name}` is not a func"))?;
                let target_store = Arc::clone(store_arc);
                linker_inst.func_new(export_name, move |_cx, _ty, params, results| {
                    let mut guard = target_store
                        .try_lock()
                        .map_err(|_| format_err!("cannot reenter registered component instance"))?;
                    func.call(&mut *guard, params, results)
                })?;
            }
            ComponentItem::ComponentInstance(sub_ty) => {
                let export_idx = inst
                    .get_export_index(&mut *store, parent_export, export_name)
                    .ok_or_else(|| {
                        format_err!("component export instance `{export_name}` not found")
                    })?;
                let mut sub_linker = linker_inst.instance(export_name)?;
                register_component_exports(
                    engine,
                    store,
                    store_arc,
                    inst,
                    Some(&export_idx),
                    sub_ty.exports(engine),
                    &mut sub_linker,
                )?;
            }
            ComponentItem::Module(_) => {
                let export_idx = inst
                    .get_export_index(&mut *store, parent_export, export_name)
                    .ok_or_else(|| {
                        format_err!("component export module `{export_name}` not found")
                    })?;
                let module = inst.get_module(&mut *store, export_idx).ok_or_else(|| {
                    format_err!("component export `{export_name}` is not a module")
                })?;
                linker_inst.module(export_name, &module)?;
            }
            ComponentItem::Resource(_) => {
                let export_idx = inst
                    .get_export_index(&mut *store, parent_export, export_name)
                    .ok_or_else(|| {
                        format_err!("component export resource `{export_name}` not found")
                    })?;
                let res_ty = inst.get_resource(&mut *store, export_idx).ok_or_else(|| {
                    format_err!("component export `{export_name}` is not a resource")
                })?;
                linker_inst.resource(export_name, res_ty, |_, _| Ok(()))?;
            }
            ComponentItem::Type(_) | ComponentItem::Component(_) | ComponentItem::CoreFunc(_) => {
                // Non-resource interface types are matched structurally by Wasmtime's
                // linker without explicit entries; uninstantiated components and core
                // functions are not registerable on `LinkerInstance`.
            }
        }
    }
    Ok(())
}

fn resolve_inst<'a>(
    active: &'a Option<ActiveInst>,
    named: &'a HashMap<String, ActiveInst>,
    id: Option<&str>,
) -> Result<&'a ActiveInst> {
    match id {
        Some(name) => named
            .get(name)
            .ok_or_else(|| format_err!("unknown instance `${name}`")),
        None => active
            .as_ref()
            .ok_or_else(|| format_err!("no active module or component instance")),
    }
}

#[allow(clippy::too_many_arguments)]
fn run_execute(
    engine: &Engine,
    core_linker: &CoreLinker<()>,
    comp_linker: &CompLinker<()>,
    active: &Option<ActiveInst>,
    named: &HashMap<String, ActiveInst>,
    core_store: &mut Store<()>,
    comp_slots: &[CompSlot],
    exec: WastExecute<'_>,
) -> Result<Vec<ActualResult>> {
    match exec {
        WastExecute::Invoke(inv) => run_invoke(active, named, core_store, comp_slots, &inv, false),
        WastExecute::Wat(mut wat) => {
            let is_comp = matches!(wat, Wat::Component(_));
            let bytes = wat.encode()?;
            if is_comp {
                let comp = Component::new(engine, &bytes)?;
                let mut store = Store::new(engine, ());
                let _ = comp_linker.instantiate(&mut store, &comp)?;
            } else {
                let module = Module::new(engine, &bytes)?;
                let _ = core_linker.instantiate(core_store, &module)?;
            }
            Ok(Vec::new())
        }
        WastExecute::Get { module, global, .. } => {
            let target = resolve_inst(active, named, module.map(|id| id.name()))?;
            match target {
                ActiveInst::Core(inst) => {
                    let g = inst
                        .get_global(&mut *core_store, global)
                        .ok_or_else(|| format_err!("export global `{global}` not found"))?;
                    let val = g.get(&mut *core_store);
                    Ok(vec![core_val_to_actual(&val, &*core_store)?])
                }
                ActiveInst::Component(_) => bail!("cannot `(get ...)` a global on a component"),
            }
        }
    }
}

fn run_invoke(
    active: &Option<ActiveInst>,
    named: &HashMap<String, ActiveInst>,
    core_store: &mut Store<()>,
    comp_slots: &[CompSlot],
    inv: &WastInvoke<'_>,
    expect_trap: bool,
) -> Result<Vec<ActualResult>> {
    let target = resolve_inst(active, named, inv.module.map(|id| id.name()))?;
    match target {
        ActiveInst::Core(inst) => {
            let func = inst
                .get_func(&mut *core_store, inv.name)
                .ok_or_else(|| format_err!("core export func `{}` not found", inv.name))?;
            let args: Vec<CoreVal> = inv
                .args
                .iter()
                .map(|arg| wast_arg_to_core(core_store, arg))
                .collect::<Result<_>>()?;
            let mut results = vec![CoreVal::I32(0); func.ty(&*core_store).results().len()];
            let call = func.call(&mut *core_store, &args, &mut results);
            if expect_trap {
                return match call {
                    Err(e) if e.downcast_ref::<wasmtime::Trap>().is_some() => Ok(Vec::new()),
                    Err(e) => Err(e),
                    Ok(()) => bail!("assert_trap expected a trap, but execution succeeded"),
                };
            }
            call?;
            results
                .iter()
                .map(|v| core_val_to_actual(v, &*core_store))
                .collect()
        }
        ActiveInst::Component(slot_idx) => {
            let slot = &comp_slots[*slot_idx];
            let mut store = slot
                .store
                .try_lock()
                .map_err(|_| format_err!("component store is already locked"))?;
            let func = lookup_comp_func(&slot.inst, &mut store, inv.name)?;
            let args: Vec<CompVal> = inv
                .args
                .iter()
                .map(wast_arg_to_comp)
                .collect::<Result<_>>()?;
            let n_results = func.ty(&*store).results().len();
            let mut results = vec![CompVal::Bool(false); n_results];
            // Component ABI failures can be reported without a core Trap.
            // Only errors during the call count, never lookup or argument decoding.
            let call = func.call(&mut *store, &args, &mut results);
            if expect_trap {
                if call.is_ok() {
                    bail!("assert_trap expected a trap, but execution succeeded");
                }
                return Ok(Vec::new());
            }
            call?;
            results
                .iter()
                .map(|v| {
                    Ok(ActualResult {
                        k: KResultItem::Comp(comp_val_to_k(v)?),
                        externref_id: None,
                    })
                })
                .collect()
        }
    }
}

fn lookup_comp_func(
    inst: &wasmtime::component::Instance,
    store: &mut Store<()>,
    name: &str,
) -> Result<wasmtime::component::Func> {
    if let Some(f) = inst.get_func(&mut *store, name) {
        return Ok(f);
    }
    if let Some((iface, func_name)) = name.split_once('#') {
        let iface_idx = inst
            .get_export_index(&mut *store, None, iface)
            .ok_or_else(|| format_err!("component export instance `{iface}` not found"))?;
        let func_idx = inst
            .get_export_index(&mut *store, Some(&iface_idx), func_name)
            .ok_or_else(|| {
                format_err!("component export func `{func_name}` in `{iface}` not found")
            })?;
        return inst
            .get_func(&mut *store, func_idx)
            .ok_or_else(|| format_err!("export `{name}` is not a component function"));
    }
    bail!("component export func `{name}` not found")
}

fn wast_arg_to_core(core_store: &mut Store<()>, arg: &WastArg<'_>) -> Result<CoreVal> {
    match arg {
        WastArg::Core(c) => match c {
            WastArgCore::I32(n) => Ok(CoreVal::I32(*n)),
            WastArgCore::I64(n) => Ok(CoreVal::I64(*n)),
            WastArgCore::F32(f) => Ok(CoreVal::F32(f.bits)),
            WastArgCore::F64(f) => Ok(CoreVal::F64(f.bits)),
            WastArgCore::RefNull(HeapType::Abstract {
                ty: wast::core::AbstractHeapType::Func,
                ..
            }) => Ok(CoreVal::FuncRef(None)),
            WastArgCore::RefNull(HeapType::Abstract {
                ty: wast::core::AbstractHeapType::Extern,
                ..
            }) => Ok(CoreVal::ExternRef(None)),
            WastArgCore::RefExtern(n) => {
                Ok(CoreVal::ExternRef(Some(ExternRef::new(core_store, *n)?)))
            }
            other => bail!("unsupported core WAST arg: {other:?}"),
        },
        WastArg::Component(v) => bail!("unexpected component arg in core invoke: {v:?}"),
        _ => bail!("unsupported WAST arg"),
    }
}

fn wast_arg_to_comp(arg: &WastArg<'_>) -> Result<CompVal> {
    match arg {
        WastArg::Component(v) => wast_val_to_comp(v),
        WastArg::Core(c) => bail!("unexpected core arg in component invoke: {c:?}"),
        _ => bail!("unsupported WAST arg"),
    }
}

fn wast_val_to_comp(v: &WastVal<'_>) -> Result<CompVal> {
    Ok(match v {
        WastVal::Bool(b) => CompVal::Bool(*b),
        WastVal::U8(n) => CompVal::U8(*n),
        WastVal::S8(n) => CompVal::S8(*n),
        WastVal::U16(n) => CompVal::U16(*n),
        WastVal::S16(n) => CompVal::S16(*n),
        WastVal::U32(n) => CompVal::U32(*n),
        WastVal::S32(n) => CompVal::S32(*n),
        WastVal::U64(n) => CompVal::U64(*n),
        WastVal::S64(n) => CompVal::S64(*n),
        WastVal::F32(f) => CompVal::Float32(f32::from_bits(f.bits)),
        WastVal::F64(f) => CompVal::Float64(f64::from_bits(f.bits)),
        WastVal::Char(c) => CompVal::Char(*c),
        WastVal::String(s) => CompVal::String((*s).to_owned()),
        WastVal::List(xs) => CompVal::List(xs.iter().map(wast_val_to_comp).collect::<Result<_>>()?),
        WastVal::Record(fs) => CompVal::Record(
            fs.iter()
                .map(|(k, val)| Ok(((*k).to_owned(), wast_val_to_comp(val)?)))
                .collect::<Result<_>>()?,
        ),
        WastVal::Tuple(xs) => {
            CompVal::Tuple(xs.iter().map(wast_val_to_comp).collect::<Result<_>>()?)
        }
        WastVal::Variant(case, pay) => CompVal::Variant(
            (*case).to_owned(),
            pay.as_deref()
                .map(wast_val_to_comp)
                .transpose()?
                .map(Box::new),
        ),
        WastVal::Enum(case) => CompVal::Enum((*case).to_owned()),
        WastVal::Option(opt) => CompVal::Option(
            opt.as_deref()
                .map(wast_val_to_comp)
                .transpose()?
                .map(Box::new),
        ),
        WastVal::Result(res) => CompVal::Result(match res {
            Ok(v) => Ok(v
                .as_deref()
                .map(wast_val_to_comp)
                .transpose()?
                .map(Box::new)),
            Err(v) => Err(v
                .as_deref()
                .map(wast_val_to_comp)
                .transpose()?
                .map(Box::new)),
        }),
        WastVal::Flags(fs) => CompVal::Flags(fs.iter().map(|s| (*s).to_owned()).collect()),
        WastVal::Map(_) => bail!("map values are not supported"),
    })
}

/// Convert a Wasmtime core value to an `ActualResult` aligned with `wasm-krs`'s
/// `<results>` cell.
///
/// `wasm-krs` normalizes all core reference results in `<results>` via
/// `NormalizeCoreResultVal` / `NormalizeRefAddr` (`addr >= 0 => 0`, `addr < 0 => -1`),
/// because Wasmtime's `Val::FuncRef(Some(Func))` and `Val::ExternRef(Some(ExternRef))`
/// are opaque handles with no store-independent numeric address. For `ExternRef`
/// created from WAST `(ref.extern N)`, we still extract `N` into `externref_id` so
/// `(assert_return ... (ref.extern M))` checks exact host-reference identity before
/// projecting to `# externref ( 0 )`.
fn core_val_to_actual(v: &CoreVal, core_store: &Store<()>) -> Result<ActualResult> {
    Ok(match v {
        CoreVal::I32(n) => ActualResult {
            k: KResultItem::Core(KCoreVal::I32(*n as u32)),
            externref_id: None,
        },
        CoreVal::I64(n) => ActualResult {
            k: KResultItem::Core(KCoreVal::I64(*n as u64)),
            externref_id: None,
        },
        CoreVal::FuncRef(None) => ActualResult {
            k: KResultItem::Core(KCoreVal::FuncRef(-1)),
            externref_id: None,
        },
        CoreVal::FuncRef(Some(_)) => ActualResult {
            k: KResultItem::Core(KCoreVal::FuncRef(0)),
            externref_id: None,
        },
        CoreVal::ExternRef(None) => ActualResult {
            k: KResultItem::Core(KCoreVal::ExternRef(-1)),
            externref_id: None,
        },
        CoreVal::ExternRef(Some(eref)) => {
            let id = eref
                .data(core_store)?
                .and_then(|d| d.downcast_ref::<u32>())
                .copied();
            ActualResult {
                k: KResultItem::Core(KCoreVal::ExternRef(0)),
                externref_id: id,
            }
        }
        other => bail!("unsupported core return value for wasm-krs results cell: {other:?}"),
    })
}

fn comp_val_to_k(v: &CompVal) -> Result<KCompVal> {
    Ok(match v {
        CompVal::Bool(b) => KCompVal::Bool(*b),
        CompVal::S8(n) => KCompVal::S8(*n),
        CompVal::U8(n) => KCompVal::U8(*n),
        CompVal::S16(n) => KCompVal::S16(*n),
        CompVal::U16(n) => KCompVal::U16(*n),
        CompVal::S32(n) => KCompVal::S32(*n),
        CompVal::U32(n) => KCompVal::U32(*n),
        CompVal::S64(n) => KCompVal::S64(*n),
        CompVal::U64(n) => KCompVal::U64(*n),
        CompVal::Char(c) => KCompVal::Char(*c as u32),
        CompVal::String(s) => KCompVal::String(s.clone()),
        CompVal::List(xs) => KCompVal::List(xs.iter().map(comp_val_to_k).collect::<Result<_>>()?),
        CompVal::Record(fs) => KCompVal::Record(
            fs.iter()
                .map(|(k, val)| Ok((k.clone(), comp_val_to_k(val)?)))
                .collect::<Result<_>>()?,
        ),
        CompVal::Tuple(xs) => KCompVal::Tuple(xs.iter().map(comp_val_to_k).collect::<Result<_>>()?),
        CompVal::Variant(case, pay) => KCompVal::Variant(
            case.clone(),
            pay.as_deref().map(comp_val_to_k).transpose()?.map(Box::new),
        ),
        CompVal::Enum(case) => KCompVal::Enum(case.clone()),
        CompVal::Option(None) => KCompVal::OptionNone,
        CompVal::Option(Some(inner)) => KCompVal::OptionSome(Box::new(comp_val_to_k(inner)?)),
        CompVal::Result(Ok(inner)) => KCompVal::ResultOk(
            inner
                .as_deref()
                .map(comp_val_to_k)
                .transpose()?
                .map(Box::new),
        ),
        CompVal::Result(Err(inner)) => KCompVal::ResultErr(
            inner
                .as_deref()
                .map(comp_val_to_k)
                .transpose()?
                .map(Box::new),
        ),
        CompVal::Flags(fs) => KCompVal::Flags(fs.clone()),
        other => bail!("unsupported component return value for wasm-krs results cell: {other:?}"),
    })
}

fn check_results(actual: &[ActualResult], expected: &[WastRet<'_>]) -> Result<()> {
    if actual.len() != expected.len() {
        bail!(
            "assert_return arity mismatch: got {}, expected {}",
            actual.len(),
            expected.len()
        );
    }
    for (act, exp) in actual.iter().zip(expected.iter()) {
        if !matches_expected(act, exp)? {
            bail!("assert_return mismatch: got {act:?}, expected {exp:?}");
        }
    }
    Ok(())
}

fn matches_expected(actual: &ActualResult, expected: &WastRet<'_>) -> Result<bool> {
    match (&actual.k, expected) {
        (KResultItem::Core(KCoreVal::FuncRef(a)), WastRet::Core(WastRetCore::RefNull(None))) => {
            Ok(*a < 0)
        }
        (KResultItem::Core(KCoreVal::ExternRef(a)), WastRet::Core(WastRetCore::RefNull(None))) => {
            Ok(*a < 0)
        }
        (KResultItem::Core(KCoreVal::FuncRef(a)), WastRet::Core(WastRetCore::RefFunc(_))) => {
            Ok(*a >= 0)
        }
        (
            KResultItem::Core(KCoreVal::ExternRef(a)),
            WastRet::Core(WastRetCore::RefExtern(None)),
        ) => Ok(*a >= 0),
        (
            KResultItem::Core(KCoreVal::ExternRef(a)),
            WastRet::Core(WastRetCore::RefExtern(Some(exp_id))),
        ) => Ok(*a >= 0 && actual.externref_id == Some(*exp_id)),
        _ => Ok(actual.k == wast_ret_to_k(expected)?),
    }
}

fn wast_ret_to_k(ret: &WastRet<'_>) -> Result<KResultItem> {
    match ret {
        WastRet::Core(c) => Ok(KResultItem::Core(match c {
            WastRetCore::I32(n) => KCoreVal::I32(*n as u32),
            WastRetCore::I64(n) => KCoreVal::I64(*n as u64),
            WastRetCore::RefNull(Some(HeapType::Abstract {
                ty: wast::core::AbstractHeapType::Func,
                ..
            })) => KCoreVal::FuncRef(-1),
            WastRetCore::RefNull(Some(HeapType::Abstract {
                ty: wast::core::AbstractHeapType::Extern,
                ..
            })) => KCoreVal::ExternRef(-1),
            WastRetCore::RefFunc(_) => KCoreVal::FuncRef(0),
            WastRetCore::RefExtern(_) => KCoreVal::ExternRef(0),
            other => bail!("unsupported core WAST expected value: {other:?}"),
        })),
        WastRet::Component(v) => Ok(KResultItem::Comp(comp_val_to_k(&wast_val_to_comp(v)?)?)),
        _ => bail!("unsupported WAST expected value"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::protocol::DEFAULT_REFUSED_END;

    fn run_ok(source: &str) -> serde_json::Value {
        let ans = run(source, false, DEFAULT_REFUSED_END);
        assert_eq!(
            ans.end, "final",
            "expected final answer, got {:?} (message: {:?})",
            ans.end, ans.message
        );
        ans.cells
            .expect("final answer must include cells")
            .remove("results")
            .expect("final answer must include results cell")
    }

    #[test]
    fn register_component_unnamed_and_import_in_consumer() {
        let script = r#"
            (component $provider
              (core module $m
                (func (export "add") (param i32 i32) (result i32)
                  (i32.add (local.get 0) (local.get 1)))
              )
              (core instance $i (instantiate $m))
              (func (export "add") (param "x" u32) (param "y" u32) (result u32)
                (canon lift (core func $i "add")))
            )
            (register "math")

            (component $consumer
              (import "math" (instance $math
                (export "add" (func (param "x" u32) (param "y" u32) (result u32)))
              ))
              (alias export $math "add" (func $add))
              (core func $add_core (canon lower (func $add)))
              (core module $m
                (import "env" "add" (func $add (param i32 i32) (result i32)))
                (func (export "add_ten") (param i32) (result i32)
                  (call $add (local.get 0) (i32.const 10)))
              )
              (core instance $env (export "add" (func $add_core)))
              (core instance $i (instantiate $m (with "env" (instance $env))))
              (func (export "add-ten") (param "x" u32) (result u32)
                (canon lift (core func $i "add_ten")))
            )

            (assert_return (invoke $consumer "add-ten" (u32.const 32)) (u32.const 42))
        "#;

        let res = run_ok(script);
        assert_eq!(
            res,
            format_result_list(&[KResultItem::Comp(KCompVal::U32(42))])
        );
    }

    #[test]
    fn register_component_named_shares_live_state() {
        let script = r#"
            (component $counter
              (core module $m
                (global $g (mut i32) (i32.const 0))
                (func (export "bump") (param i32) (result i32)
                  (global.set $g (i32.add (global.get $g) (local.get 0)))
                  (global.get $g))
              )
              (core instance $i (instantiate $m))
              (func (export "bump") (param "n" u32) (result u32)
                (canon lift (core func $i "bump")))
            )
            (component $other)
            (register "counter" $counter)

            (component $caller
              (import "counter" (instance $c
                (export "bump" (func (param "n" u32) (result u32)))
              ))
              (alias export $c "bump" (func $bump))
              (core func $bump_core (canon lower (func $bump)))
              (core module $m
                (import "env" "bump" (func $bump (param i32) (result i32)))
                (func (export "bump_twice") (param i32) (result i32)
                  (drop (call $bump (local.get 0)))
                  (call $bump (local.get 0)))
              )
              (core instance $env (export "bump" (func $bump_core)))
              (core instance $i (instantiate $m (with "env" (instance $env))))
              (func (export "bump-twice") (param "n" u32) (result u32)
                (canon lift (core func $i "bump_twice")))
            )

            (assert_return (invoke $counter "bump" (u32.const 5)) (u32.const 5))
            (assert_return (invoke $caller "bump-twice" (u32.const 3)) (u32.const 11))
            (assert_return (invoke $counter "bump" (u32.const 1)) (u32.const 12))
        "#;

        let res = run_ok(script);
        assert_eq!(
            res,
            format_result_list(&[
                KResultItem::Comp(KCompVal::U32(5)),
                KResultItem::Comp(KCompVal::U32(11)),
                KResultItem::Comp(KCompVal::U32(12)),
            ])
        );
    }

    #[test]
    fn register_component_nested_instance_and_module_exports() {
        let script = r#"
            (component $provider
              (core module $leaf
                (func (export "val") (result i32) (i32.const 7))
              )
              (core instance $li (instantiate $leaf))
              (func $f (result u32) (canon lift (core func $li "val")))
              (instance $sub (export "val" (func $f)))
              (export "sub" (instance $sub))
              (export "leaf-mod" (core module $leaf))
            )
            (register "prov" $provider)

            (component $consumer
              (import "prov" (instance $p
                (export "sub" (instance
                  (export "val" (func (result u32)))
                ))
                (export "leaf-mod" (core module
                  (export "val" (func (result i32)))
                ))
              ))
              (alias export $p "sub" (instance $sub))
              (alias export $sub "val" (func $val))
              (alias export $p "leaf-mod" (core module $leaf))
              (core func $val_core (canon lower (func $val)))
              (core instance $li (instantiate $leaf))
              (core module $m
                (import "a" "val" (func $a (result i32)))
                (import "b" "val" (func $b (result i32)))
                (func (export "sum") (result i32)
                  (i32.add (call $a) (call $b)))
              )
              (core instance $a_inst (export "val" (func $val_core)))
              (core instance $mi (instantiate $m (with "a" (instance $a_inst)) (with "b" (instance $li))))
              (func (export "sum") (result u32) (canon lift (core func $mi "sum")))
            )

            (assert_return (invoke $consumer "sum") (u32.const 14))
        "#;

        let res = run_ok(script);
        assert_eq!(
            res,
            format_result_list(&[KResultItem::Comp(KCompVal::U32(14))])
        );
    }

    #[test]
    fn register_component_shadowing_replaces_previous_exports() {
        let script = r#"
            (component $v1
              (core module $m
                (func (export "id") (result i32) (i32.const 1))
                (func (export "old") (result i32) (i32.const 99))
              )
              (core instance $i (instantiate $m))
              (func (export "id") (result u32) (canon lift (core func $i "id")))
              (func (export "old") (result u32) (canon lift (core func $i "old")))
            )
            (register "svc" $v1)

            (component $v2
              (core module $m
                (func (export "id") (result i32) (i32.const 2))
              )
              (core instance $i (instantiate $m))
              (func (export "id") (result u32) (canon lift (core func $i "id")))
            )
            (register "svc" $v2)

            (component $consumer
              (import "svc" (instance $svc
                (export "id" (func (result u32)))
              ))
              (alias export $svc "id" (func $id))
              (core func $id_core (canon lower (func $id)))
              (core module $m
                (import "env" "id" (func $id (result i32)))
                (func (export "id") (result i32) (call $id))
              )
              (core instance $env (export "id" (func $id_core)))
              (core instance $i (instantiate $m (with "env" (instance $env))))
              (func (export "id") (result u32) (canon lift (core func $i "id")))
            )

            (assert_return (invoke $consumer "id") (u32.const 2))
        "#;
        assert_eq!(
            run_ok(script),
            format_result_list(&[KResultItem::Comp(KCompVal::U32(2))])
        );

        // Stale export "old" from $v1 must no longer be visible after shadowing with $v2.
        let stale_script = r#"
            (component $v1
              (core module $m (func (export "old") (result i32) (i32.const 99)))
              (core instance $i (instantiate $m))
              (func (export "old") (result u32) (canon lift (core func $i "old")))
            )
            (register "svc" $v1)
            (component $v2)
            (register "svc" $v2)
            (component $consumer
              (import "svc" (instance $svc
                (export "old" (func (result u32)))
              ))
            )
        "#;
        let ans = run(stale_script, false, "customTrap");
        assert_eq!(ans.end, "rejected");
        assert_eq!(
            ans.refused.as_ref().map(|r| r.end.as_str()),
            Some("customTrap")
        );
    }

    #[test]
    fn core_funcref_and_externref_results_normalize_and_check_identity() {
        let script = r#"
            (module $refs
              (func $target)
              (elem declare func $target)
              (func (export "null_fn") (result funcref) (ref.null func))
              (func (export "nonnull_fn") (result funcref) (ref.func $target))
              (func (export "null_ext") (result externref) (ref.null extern))
              (func (export "id_ext") (param externref) (result externref) (local.get 0))
            )
            (assert_return (invoke $refs "null_fn") (ref.null func))
            (assert_return (invoke $refs "nonnull_fn") (ref.func))
            (invoke $refs "nonnull_fn")
            (assert_return (invoke $refs "null_ext") (ref.null extern))
            (assert_return (invoke $refs "id_ext" (ref.extern 42)) (ref.extern 42))
            (assert_return (invoke $refs "id_ext" (ref.extern 7)) (ref.extern))
            (invoke $refs "id_ext" (ref.extern 99))
        "#;

        let res = run_ok(script);
        assert_eq!(
            res,
            format_result_list(&[
                KResultItem::Core(KCoreVal::FuncRef(-1)),
                KResultItem::Core(KCoreVal::FuncRef(0)),
                KResultItem::Core(KCoreVal::FuncRef(0)),
                KResultItem::Core(KCoreVal::ExternRef(-1)),
                KResultItem::Core(KCoreVal::ExternRef(0)),
                KResultItem::Core(KCoreVal::ExternRef(0)),
                KResultItem::Core(KCoreVal::ExternRef(0)),
            ])
        );

        // Mismatched `(ref.extern N)` in `assert_return` must be rejected.
        let mismatch = r#"
            (module
              (func (export "id") (param externref) (result externref) (local.get 0))
            )
            (assert_return (invoke "id" (ref.extern 42)) (ref.extern 99))
        "#;
        let ans = run(mismatch, false, "crate::semantics::trapped");
        assert_eq!(ans.end, "rejected");
        assert_eq!(
            ans.refused.as_ref().map(|r| r.end.as_str()),
            Some("crate::semantics::trapped")
        );
    }

    #[test]
    fn failed_lookup_is_not_a_guest_trap() {
        for script in [
            r#"(module) (assert_trap (invoke "missing") "unreachable")"#,
            r#"(component) (assert_trap (invoke "missing") "unreachable")"#,
        ] {
            assert_eq!(run(script, false, "trap").end, "rejected");
        }
        let actual = r#"(module (func (export "boom") unreachable))
                         (assert_trap (invoke "boom") "unreachable")"#;
        assert_eq!(run(actual, false, "trap").end, "final");
    }

    #[test]
    fn replacing_a_core_registration_removes_old_exports() {
        let script = r#"(module (func (export "old")))
                        (register "provider")
                        (module (func (export "new")))
                        (register "provider")
                        (module (import "provider" "old" (func)))"#;
        assert_eq!(run(script, false, "trap").end, "rejected");
    }

    #[test]
    fn trapping_component_does_not_poison_unrelated_components() {
        let script = r#"
            (component $c1
              (core module $m (func (export "boom") (unreachable)))
              (core instance $i (instantiate $m))
              (func (export "boom") (canon lift (core func $i "boom")))
            )
            (assert_trap (invoke $c1 "boom") "unreachable")

            (component $c2
              (core module $m (func (export "ok") (result i32) (i32.const 7)))
              (core instance $i (instantiate $m))
              (func (export "ok") (result u32) (canon lift (core func $i "ok")))
            )
            (assert_return (invoke $c2 "ok") (u32.const 7))
        "#;
        assert_eq!(
            run_ok(script),
            format_result_list(&[KResultItem::Comp(KCompVal::U32(7))])
        );
    }
}
