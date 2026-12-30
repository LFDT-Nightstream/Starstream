use super::*;
use crate::{VerificationProgram, common, decode_captured_execution, prepare_verification};
use sha2::{Digest, Sha256};
use starstream_interleaving_prover::transaction_commitment;

fn prepare(wasm: &[u8], proof: &EncodedTransactionProof) -> wasmtime::Result<PreparedVerification> {
    let digest = Sha256::digest(wasm).into();
    prepare_verification(
        &[VerificationProgram {
            wasm,
            contract_digest: &digest,
            coordination_exports: &["other", "spend"],
            is_original_image: true,
            input_utxos: &[],
            input_tokens: &[],
            new_utxos: &[],
            new_tokens: &[],
        }],
        proof.circuit_sizes()?,
    )
}

fn commitment(proof: &EncodedTransactionProof, statement: &TransactionStatement) -> [u64; 4] {
    let roots = proof
        .instances
        .iter()
        .map(|i| (i.coroutine, i.last.comm_chain))
        .collect();
    transaction_commitment(statement, &roots).unwrap()
}

#[tokio::test]
#[ignore = "requires a release build and the trusted proof package"]
async fn verifier_rejects_rewritten_claims_even_with_a_matching_commitment() -> wasmtime::Result<()>
{
    let (contracts, _) = common::DISTINCT_UTXO_TYPES
        .split_once("script fn example()")
        .unwrap();
    let source = format!(
        "{contracts}script fn spend() {{
            let a = FinishableCounter::new(10);
            let b = FinishableCounter::new(20);
            a.bump();
            b.finish();
        }}
        script fn other() {{ let a = FinishableCounter::new(10); }}"
    );
    let (traced, registry) =
        common::trace_coordination_script_with_registry(&source, "spend").await?;
    let execution = decode_captured_execution(&registry, [])?;
    let statement = &execution.transaction.statement;
    let (proof, _) = TransactionProver::new(Engine::Optimized).prove(&registry, &execution)?;
    let encoded = proof.encode_proof()?;
    let expected = prepare(&traced.wasm, &encoded)?;
    let bytes = minicbor::to_vec(&encoded)?;
    let original = || minicbor::decode::<EncodedTransactionProof>(&bytes).unwrap();
    let digest = commitment(&encoded, statement);
    let at = encoded
        .final_state
        .windows(digest.len())
        .position(|w| w == digest)
        .unwrap();
    let mut verifier = TransactionProver::new(Engine::Optimized);
    let decoded = encoded.decode_proof(&expected)?;
    verifier.verify(&decoded, &expected, statement)?;
    assert_eq!(minicbor::to_vec(decoded.encode_proof()?)?, bytes);

    let mut reject = |name: &str,
                      mut changed: EncodedTransactionProof,
                      expected: &PreparedVerification,
                      statement: &TransactionStatement|
     -> wasmtime::Result<()> {
        let digest = commitment(&changed, statement);
        changed.final_state[at..at + digest.len()].copy_from_slice(&digest);
        let wire = minicbor::to_vec(changed)?;
        let decoded = minicbor::decode::<EncodedTransactionProof>(&wire)?.decode_proof(expected)?;
        decoded.check_claims(statement)?;
        let error = verifier
            .verify(&decoded, expected, statement)
            .expect_err(name);
        assert!(
            format!("{error:#}").contains("invalid joint transaction proof"),
            "{name}: {error:#}"
        );
        Ok(())
    };

    type Edit = fn(&mut EncodedTransactionProof);
    let edits: &[(&str, Edit)] = &[
        ("terminal PC", |p| p.instances[1].last.pc ^= 1),
        ("communication root", |p| {
            p.instances[1].last.comm_chain[0] ^= 1
        }),
        ("Wasm steps", |p| p.instances[1].run.steps += 1),
        ("interleaving steps", |p| p.interleaving.steps += 1),
        ("Wasm RAM commitment", |p| {
            p.instances[1].run.ram_commitment[0] ^= 1
        }),
        ("interleaving RAM commitment", |p| {
            p.interleaving.ram_commitment[0] ^= 1
        }),
        ("lane order", |p| p.instances.swap(1, 2)),
        ("coroutine assignment", |p| {
            let [_, a, b] = p.instances.as_mut_slice() else {
                panic!("expected two UTXOs")
            };
            std::mem::swap(&mut a.coroutine, &mut b.coroutine);
        }),
        ("missing lane", |p| {
            p.instances.pop();
        }),
        ("extra method", |p| p.methods.push([u32::MAX; 8])),
    ];
    for &(name, edit) in edits {
        let mut changed = original();
        edit(&mut changed);
        reject(name, changed, &expected, statement)?;
    }
    let mut changed = original();
    changed.instances[0].entry_fref = traced.templates.export_fref("other").unwrap();
    reject("entry state", changed, &expected, statement)?;
    for index in 0..original().methods.len() {
        let mut changed = original();
        changed.methods[index][7] ^= 1;
        reject("method dictionary", changed, &expected, statement)?;
    }

    type ChangeStatement = fn(&mut TransactionStatement);
    let fields: &[(&str, ChangeStatement)] = &[
        ("entry script", |s| s.entry.script.0[0] ^= 1),
        ("entry arguments", |s| s.entry.arguments.0[0] ^= 1),
        ("output storage", |s| s.outputs[0].storage.0[0] ^= 1),
        ("output methods", |s| s.outputs[0].methods[0].0[0] ^= 1),
        ("signers", |s| s.signers.extend([7])),
    ];
    for &(name, edit) in fields {
        let mut changed = statement.clone();
        edit(&mut changed);
        reject(name, original(), &expected, &changed)?;
    }

    let mut extra = original();
    let mut copy = original().instances.pop().unwrap();
    copy.coroutine = CoroutineId::Utxo(2).encoded();
    extra.instances.push(copy);
    reject("extra lane", extra, &expected, statement)?;

    let (other, registry) = common::trace_coordination_script_with_registry(
        &source.replace("::new(20)", "::new(21)"),
        "spend",
    )
    .await?;
    let mut changed = original();
    let mut apps = Applications::default();
    for (instance, (index, captured)) in changed.instances.iter_mut().zip(registry.instances()?) {
        let input = WasmInput::from_capture(index, captured, &mut apps)?;
        let id = program_id(&input.program);
        assert_ne!(instance.program, id);
        instance.program = id;
    }
    reject(
        "different program",
        changed,
        &prepare(&other.wasm, &original())?,
        statement,
    )?;

    let mut duplicate = original();
    duplicate
        .instances
        .push(original().instances.pop().unwrap());
    let decoded = duplicate.decode_proof(&expected)?;
    let error = verifier
        .verify(&decoded, &expected, statement)
        .expect_err("duplicate coroutine");
    assert_eq!(error.to_string(), "two instances claim the same coroutine");
    Ok(())
}
