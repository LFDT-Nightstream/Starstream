use super::*;
use crate::{common, decode_captured_execution};
use serde_json::json;
use sha2::{Digest, Sha256};
use std::{fs, io::Write};

const SOURCE: &str =
    include_str!("../../../../starstream-ledger/tests/proving/authorized_amount.star");

fn lane(name: &str, template: &Run, run: &Execution) -> serde_json::Value {
    let [step] = run.steps.as_slice() else {
        panic!("expected one step per lane")
    };
    let g = template.geometry;
    assert_eq!(template.rom, run.start.rom);
    assert_eq!(step.values.len(), template.variables);
    let ops: Vec<_> = step.ops.iter().map(|op| &op[..7]).collect();
    let values: Vec<_> = step.values.iter().map(|word| word.get()).collect();
    json!({
        "name": name, "circuit_rows": template.circuit_rows,
        "geometry": [g.r, g.mu, g.w_ts, g.b_ops, g.b_scan, g.n, g.s_max],
        "rom": template.rom, "ram": run.start.ram,
        "app_in": [template.app_in.start, template.app_in.end],
        "app_out": [template.app_out.start, template.app_out.end],
        "app_aux": [template.app_aux.start, template.app_aux.end],
        "op_slots": [template.op_slots.start, template.op_slots.end],
        "op_fields": template.op_fields, "op_words": template.op_words,
        "state": template.state, "declared_boolean": template.declared_boolean,
        "values": values, "ops": ops,
        "final_ts": step.ops.iter().filter(|op| op[0] == 0).count(),
    })
}

#[tokio::test]
#[ignore = "record the native DR-041 inputs under target/ordered-create"]
async fn record_ordered_create() -> wasmtime::Result<()> {
    let (traced, registry) =
        common::trace_coordination_script_with_registry(SOURCE, "create").await?;
    let execution = decode_captured_execution(&registry, [])?;
    let mut apps = Applications::default();
    let native = apps.capture(&registry, &execution, &mut WasmScratch::default())?;
    let [coord, utxo] = native.instances.as_slice() else {
        bail!("expected two Wasm lanes")
    };
    assert_eq!([coord.size, utxo.size], [WasmSize::Small; 2]);
    assert_eq!(
        [coord.coroutine, utxo.coroutine],
        [
            CoroutineId::Coord(1).encoded(),
            CoroutineId::Utxo(0).encoded()
        ]
    );
    let wasm = apps.wasm_template(coord.size, &coord.program)?;
    let il = apps.interleaving()?;
    let program = il.program(&native.methods, &execution.transaction.statement)?;
    let interleaving = il
        .template(&program)
        .map_err(wasmtime::Error::from_anyhow)?;
    let digest: [u8; 32] = Sha256::digest(&traced.wasm).into();
    let lanes = [
        lane("Coord(1)", &wasm, &native.wasm[0].1),
        lane("Utxo(0)", &wasm, &native.wasm[1].1),
        lane("interleaving", &interleaving, &native.interleaving),
    ];
    let out = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../target/ordered-create");
    fs::create_dir_all(&out)?;
    fs::write(out.join("authorized-amount.wasm"), &traced.wasm)?;
    fs::write(
        out.join("input.json"),
        serde_json::to_vec(&json!({"digest": digest, "lanes": lanes}))?,
    )?;
    let rows = [&wasm, &interleaving].map(|template| {
        template
            .rows
            .iter()
            .map(|row| {
                [&row.a, &row.b, &row.c].map(|form| {
                    let terms: Vec<_> = form.terms.iter().map(|&(var, c)| (var, c.get())).collect();
                    (form.constant.get(), terms)
                })
            })
            .collect::<Vec<_>>()
    });
    let mut output = std::io::BufWriter::new(fs::File::create(out.join("rows.json"))?);
    serde_json::to_writer(&mut output, &rows)?;
    output.flush()?;
    Ok(())
}

fn compare(name: &str, bytes: &[u8]) -> wasmtime::Result<()> {
    let path = lane_package()
        .with_file_name("starstream")
        .join("ordered_create")
        .join(name);
    let expected = fs::read(&path)?;
    ensure!(
        bytes.len() == expected.len(),
        "{name}: got {} bytes, expected {}",
        bytes.len(),
        expected.len()
    );
    if let Some(index) = bytes.iter().zip(expected).position(|(&a, b)| a != b) {
        bail!("{name}: native and Lean proofs differ at byte {index}");
    }
    Ok(())
}

#[tokio::test]
#[ignore = "prove three fresh native creates and compare both complete proofs to Lean"]
async fn native_ordered_create_matches_lean() -> wasmtime::Result<()> {
    let mut executions = Vec::new();
    for _ in 0..3 {
        let (traced, registry) =
            common::trace_coordination_script_with_registry(SOURCE, "create").await?;
        compare("authorized-amount.wasm", &traced.wasm)?;
        let execution = decode_captured_execution(&registry, [])?;
        executions.push((registry, execution));
    }
    let mut runtime = TransactionProver::new(Engine::Optimized);
    let (registry, execution) = &executions[0];
    let (direct, _) = runtime.prove(registry, execution)?;
    compare("direct.bin", &direct.proof.joint)?;
    let captures = executions
        .iter()
        .map(|(registry, execution)| {
            runtime
                .applications
                .capture(registry, execution, &mut runtime.scratch)
        })
        .collect::<wasmtime::Result<Vec<_>>>()?;
    let Some((_, Backend::Prover(prover))) = &runtime.cached else {
        bail!("missing native create setup")
    };
    let starts: Vec<Vec<_>> = captures
        .iter()
        .map(|tx| {
            tx.wasm
                .iter()
                .map(|(id, lane)| (*id, lane.start.clone()))
                .collect()
        })
        .collect();
    let statements: Vec<_> = captures
        .iter()
        .zip(&starts)
        .map(|(tx, wasm)| live::Statement::new(wasm, &tx.interleaving.start))
        .collect();
    prover.verifier().verify(&statements[..1], &direct.proof)?;
    let mut run = prover.start();
    for tx in &captures {
        run.push(&live::Transaction::new(&tx.wasm, &tx.interleaving))?;
    }
    let folded = run.compress()?;
    ensure!(
        folded.runs.len() == 9 && folded.runs.iter().all(|lane| lane.steps == 1),
        "expected three one-step executions per lane"
    );
    assert_eq!(direct.proof.runs, folded.runs[..3]);
    prover.verifier().verify(&statements, &folded)?;
    compare("joint.bin", &folded.joint)
}
