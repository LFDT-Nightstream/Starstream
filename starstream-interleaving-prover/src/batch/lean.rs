use std::{collections::BTreeMap, fmt::Write, path::PathBuf};

use super::Batch;
use crate::{
    Error,
    ivc_state::{COROUTINE_ID_RADIX, CoroutineId, CoroutineKind, CurrPhase, TxPhase},
    memory::MemoryId,
};

/// Export the single-step circuit used by the batched prover as Lean modules.
pub fn export_lean() -> Result<BTreeMap<PathBuf, String>, Error> {
    let batch = Batch::new(1)?;
    let mut modules = neo_application::export_lean(
        "StarstreamCircuit",
        &batch.relation,
        &batch.memory,
        &batch.continuity,
        |owner| format!("{owner:?}"),
        MemoryId::to_string,
    )?;
    modules.insert(
        "StarstreamCircuit/Encoding.lean".into(),
        export_state_encoding(),
    );
    Ok(modules)
}

fn export_state_encoding() -> String {
    let mut source = String::from("namespace StarstreamCircuit.Encoding\n\n");
    for phase in [TxPhase::Loading, TxPhase::Running, TxPhase::Finished] {
        writeln!(source, "def TxPhase.{phase:?} : Int := {}", phase as u8).unwrap();
    }
    for phase in [
        CurrPhase::Executing,
        CurrPhase::ConstructorExecuting,
        CurrPhase::Registering,
        CurrPhase::EffectHandlerExecuting,
        CurrPhase::CtorEnterPending,
        CurrPhase::CallEnterPending,
        CurrPhase::CallResultPending,
        CurrPhase::NewResourceHandlePending,
        CurrPhase::EffectHandlerPending,
        CurrPhase::EffectResumePending,
    ] {
        writeln!(source, "def CurrPhase.{phase:?} : Int := {}", phase.value()).unwrap();
    }
    for kind in [
        CoroutineKind::Coord,
        CoroutineKind::Utxo,
        CoroutineKind::Token,
    ] {
        writeln!(source, "def CoroutineKind.{kind:?} : Int := {}", kind.tag()).unwrap();
    }
    writeln!(
        source,
        "def packCoroutine (index tag : Int) : Int := {COROUTINE_ID_RADIX} * index + tag\n"
    )
    .unwrap();
    for index in [0, 1] {
        for (kind, id) in [
            (CoroutineKind::Coord, CoroutineId::Coord(index)),
            (CoroutineKind::Utxo, CoroutineId::Utxo(index)),
            (CoroutineKind::Token, CoroutineId::Token(index)),
        ] {
            let packed = id.checked_encoded().expect("sample coroutine ID fits");
            writeln!(
                source,
                "example : packCoroutine {index} CoroutineKind.{kind:?} = {packed} := by decide"
            )
            .unwrap();
        }
    }
    source.push_str("\nend StarstreamCircuit.Encoding\n");
    source
}
