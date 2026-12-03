//! Wasmtime 51 comparator for Core Wasm + Component Model `.wast` scripts.

use std::collections::HashMap;

use wasmtime::component::{Component, Linker as CompLinker, Val as CompVal};
use wasmtime::error::Context;
use wasmtime::{
    Config, Engine, Linker as CoreLinker, Module, Result, Store, Val as CoreVal, bail, format_err,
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
    store: Store<()>,
    inst: wasmtime::component::Instance,
}

pub fn run(source: &str, component_model_implements: bool) -> Answer {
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
        Err(e) => Answer::refused(format!("{e:#}")),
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
    let comp_linker: CompLinker<()> = CompLinker::new(&engine);

    let mut comp_slots: Vec<CompSlot> = Vec::new();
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
                    comp_slots.push(CompSlot { store, inst });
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
                        core_linker
                            .instance(&mut core_store, name, *inst)
                            .with_context(|| format!("failed to register core module `{name}`"))?;
                    }
                    ActiveInst::Component(_) => {
                        bail!(
                            "top-level `(register ...)` of components is not yet wired in wasmtime comparator"
                        );
                    }
                }
            }

            WastDirective::Invoke(inv) => {
                let vals = run_invoke(&active, &named, &mut core_store, &mut comp_slots, &inv)?;
                all_results.extend(vals);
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
                    &mut comp_slots,
                    exec,
                )?;
                check_results(&actual, &expected)?;
                all_results.extend(actual);
            }

            WastDirective::AssertTrap { exec, .. } => {
                let outcome = run_execute(
                    &engine,
                    &core_linker,
                    &comp_linker,
                    &active,
                    &named,
                    &mut core_store,
                    &mut comp_slots,
                    exec,
                );
                if outcome.is_ok() {
                    bail!("assert_trap expected a trap, but execution succeeded");
                }
            }

            other => {
                bail!("unsupported WAST directive in wasmtime comparator: {other:?}");
            }
        }
    }

    Ok(all_results)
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
    comp_slots: &mut [CompSlot],
    exec: WastExecute<'_>,
) -> Result<Vec<KResultItem>> {
    match exec {
        WastExecute::Invoke(inv) => run_invoke(active, named, core_store, comp_slots, &inv),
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
                    Ok(vec![KResultItem::Core(core_val_to_k(&g.get(core_store))?)])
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
    comp_slots: &mut [CompSlot],
    inv: &WastInvoke<'_>,
) -> Result<Vec<KResultItem>> {
    let target = resolve_inst(active, named, inv.module.map(|id| id.name()))?;
    match target {
        ActiveInst::Core(inst) => {
            let func = inst
                .get_func(&mut *core_store, inv.name)
                .ok_or_else(|| format_err!("core export func `{}` not found", inv.name))?;
            let args: Vec<CoreVal> = inv
                .args
                .iter()
                .map(wast_arg_to_core)
                .collect::<Result<_>>()?;
            let mut results = vec![CoreVal::I32(0); func.ty(&*core_store).results().len()];
            func.call(&mut *core_store, &args, &mut results)?;
            results
                .iter()
                .map(|v| Ok(KResultItem::Core(core_val_to_k(v)?)))
                .collect()
        }
        ActiveInst::Component(slot_idx) => {
            let slot = &mut comp_slots[*slot_idx];
            let func = lookup_comp_func(&slot.inst, &mut slot.store, inv.name)?;
            let args: Vec<CompVal> = inv
                .args
                .iter()
                .map(wast_arg_to_comp)
                .collect::<Result<_>>()?;
            let n_results = func.ty(&slot.store).results().len();
            let mut results = vec![CompVal::Bool(false); n_results];
            func.call(&mut slot.store, &args, &mut results)?;
            results
                .iter()
                .map(|v| Ok(KResultItem::Comp(comp_val_to_k(v)?)))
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

fn wast_arg_to_core(arg: &WastArg<'_>) -> Result<CoreVal> {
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

fn core_val_to_k(v: &CoreVal) -> Result<KCoreVal> {
    Ok(match v {
        CoreVal::I32(n) => KCoreVal::I32(*n as u32),
        CoreVal::I64(n) => KCoreVal::I64(*n as u64),
        CoreVal::FuncRef(None) => KCoreVal::FuncRef(-1),
        CoreVal::FuncRef(Some(_)) => KCoreVal::FuncRef(0),
        CoreVal::ExternRef(None) => KCoreVal::ExternRef(-1),
        CoreVal::ExternRef(Some(_)) => KCoreVal::ExternRef(0),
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

fn check_results(actual: &[KResultItem], expected: &[WastRet<'_>]) -> Result<()> {
    if actual.len() != expected.len() {
        bail!(
            "assert_return arity mismatch: got {}, expected {}",
            actual.len(),
            expected.len()
        );
    }
    for (act, exp) in actual.iter().zip(expected.iter()) {
        let exp_k = wast_ret_to_k(exp)?;
        if act != &exp_k {
            bail!("assert_return mismatch: got {act:?}, expected {exp_k:?}");
        }
    }
    Ok(())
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
            other => bail!("unsupported core WAST expected value: {other:?}"),
        })),
        WastRet::Component(v) => Ok(KResultItem::Comp(comp_val_to_k(&wast_val_to_comp(v)?)?)),
        _ => bail!("unsupported WAST expected value"),
    }
}
