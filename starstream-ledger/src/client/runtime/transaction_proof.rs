use minicbor::{Decode, Encode};
use starstream_proving_runtime::{
    EncodedJointTransactionProof, EncodedTransactionProof, EntryCall, InputUtxo, MethodHash,
    OutputUtxo, ProofSizes, StarstreamValue, TransactionStatement, WasmSize,
    coordination_script_identity, flat_value_root,
};
use wasmparser::ValType;

use super::proving::get_or_insert_program;
use super::*;

#[derive(Encode, Decode)]
struct SubmittedProof<P> {
    #[cbor(
        n(0),
        encode_with = "crate::encode_cbor_digest",
        decode_with = "crate::decode_cbor_digest"
    )]
    contract: [u8; 32],
    #[n(1)]
    script: String,
    #[n(2)]
    arguments: [u64; 4],
    #[n(3)]
    outputs: Vec<(u32, Vec<[u32; 8]>)>,
    #[n(4)]
    proof: P,
    #[n(5)]
    resource_ids: [u32; 4],
}

impl<P> SubmittedProof<P> {
    fn new(contract: [u8; 32], script: &str, statement: &TransactionStatement, proof: P) -> Self {
        Self {
            contract,
            script: script.into(),
            arguments: statement.entry.arguments.0,
            resource_ids: statement.entry.resource_ids,
            outputs: statement
                .outputs
                .iter()
                .map(|o| (o.utxo, o.methods.iter().map(|m| m.0).collect()))
                .collect(),
            proof,
        }
    }
}

pub fn attach_proof(
    transaction: &mut Transaction,
    contract: [u8; 32],
    script: &str,
    statement: &TransactionStatement,
    proof: &TransactionProof,
) -> anyhow::Result<ProofSizes> {
    let submitted = SubmittedProof::new(contract, script, statement, proof.encode_proof()?);
    let sizes = submitted.proof.component_sizes();
    transaction.proof = minicbor::to_vec(submitted)?.into();
    Ok(sizes)
}

/// Attach a joint proof, which only [`verify_joint_transaction_proof`] accepts.
pub fn attach_joint_proof(
    transaction: &mut Transaction,
    contract: [u8; 32],
    script: &str,
    statement: &TransactionStatement,
    proof: &JointTransactionProof,
) -> anyhow::Result<()> {
    let submitted = SubmittedProof::new(contract, script, statement, proof.encode_proof()?);
    transaction.proof = minicbor::to_vec(submitted)?.into();
    Ok(())
}

fn storage_root(
    contract: &CompiledContract,
    output: &TransactionOutput,
) -> anyhow::Result<StarstreamValue> {
    let export = contract.get_utxo(&output.instance)?;
    let Some(storage) = export.storage() else {
        anyhow::ensure!(
            output.storage.is_empty(),
            "unexpected storage for stateless UTXO"
        );
        return Ok(StarstreamValue::UNIT_VALUE);
    };
    let record = unpack_val(Type::Record(storage.ty().clone()), &output.storage)?;
    let Val::Record(fields) = record else {
        anyhow::bail!("expected storage record")
    };
    let mut types = Vec::with_capacity(fields.len());
    let mut words = Vec::with_capacity(fields.len());
    for (_, field) in fields {
        let (ty, word) = match field {
            Val::S32(x) => (ValType::I32, u64::from(x.cast_unsigned())),
            Val::U32(x) => (ValType::I32, u64::from(x)),
            Val::S64(x) => (ValType::I64, x.cast_unsigned()),
            Val::U64(x) => (ValType::I64, x),
            _ => anyhow::bail!("unsupported storage record field {field:?}"),
        };
        types.push(ty);
        words.push(word);
    }
    Ok(flat_value_root(&types, &words))
}

/// Verify the transaction's execution proof using the contract store and referenced outputs.
/// The proof binds the transaction's required signers. The ledger authenticates signatures separately.
pub async fn verify_transaction_proof(
    prover: &mut TransactionProver,
    transaction: &Transaction,
    client: &impl Client,
    engine: &Engine,
    wizer: &Wizer,
) -> anyhow::Result<()> {
    let submitted = decode_submitted::<EncodedTransactionProof>(transaction)?;
    let sizes = submitted.proof.circuit_sizes()?;
    let (expected, statement) =
        prepare_submitted(&submitted, sizes, transaction, client, engine, wizer).await?;
    let proof = submitted.proof.decode_proof(&expected)?;
    prover.verify(&proof, &expected, &statement)?;
    Ok(())
}

/// Verify a transaction that must carry a joint proof, with the same trusted inputs and duties as
/// [`verify_transaction_proof`]. Neither function accepts the other's proof.
pub async fn verify_joint_transaction_proof(
    prover: &mut JointTransactionProver,
    transaction: &Transaction,
    client: &impl Client,
    engine: &Engine,
    wizer: &Wizer,
) -> anyhow::Result<()> {
    let submitted = decode_submitted::<EncodedJointTransactionProof>(transaction)?;
    let sizes = submitted.proof.circuit_sizes()?;
    let (expected, statement) =
        prepare_submitted(&submitted, sizes, transaction, client, engine, wizer).await?;
    let proof = submitted.proof.decode_proof(&expected)?;
    prover.verify(&proof, &expected, &statement)?;
    Ok(())
}

fn decode_submitted<'b, P: Decode<'b, ()>>(
    transaction: &'b Transaction,
) -> anyhow::Result<SubmittedProof<P>> {
    let mut decoder = minicbor::Decoder::new(&transaction.proof);
    let submitted = decoder.decode()?;
    anyhow::ensure!(
        decoder.position() == transaction.proof.len(),
        "trailing transaction proof bytes"
    );
    Ok(submitted)
}

/// Rebuild the programs and statement from the contract store and referenced outputs. `sizes`
/// may come from the proof because they select fixed circuit profiles only.
async fn prepare_submitted<P>(
    submitted: &SubmittedProof<P>,
    sizes: Vec<WasmSize>,
    transaction: &Transaction,
    client: &impl Client,
    engine: &Engine,
    wizer: &Wizer,
) -> anyhow::Result<(PreparedVerification, TransactionStatement)> {
    anyhow::ensure!(
        submitted.outputs.len() == transaction.outputs.len(),
        "output count mismatch"
    );
    let wasm = client.get_contract(submitted.contract).await?;
    anyhow::ensure!(
        <[u8; 32]>::from(Sha256::digest(&wasm)) == submitted.contract,
        "entry contract digest mismatch"
    );
    let mut imports = HashMap::new();
    let root = compile_contract(
        client,
        engine,
        wizer,
        &wasm,
        &submitted.contract,
        &mut imports,
    )
    .await?;
    root.get_coordination_script(&submitted.script)?;
    let entry = EntryCall {
        resource_ids: submitted.resource_ids,
        script: coordination_script_identity(
            &root.instrumented,
            &submitted.contract,
            &submitted.script,
        )?,
        arguments: StarstreamValue(submitted.arguments),
    };
    let mut sources = Vec::new();
    get_or_insert_program(&mut sources, &root, &submitted.contract).is_original_image = true;
    // Contracts as stored, without an input snapshot: what constructors run on.
    let mut originals = HashMap::from([(submitted.contract, root.clone())]);
    let mut storage_contracts = HashMap::from([(submitted.contract, root)]);
    let mut inputs = Vec::with_capacity(transaction.inputs.len());
    let mut input_exports = Vec::with_capacity(transaction.inputs.len());
    for input in &transaction.inputs {
        let utxo = client.get_input_utxo(input).await?;
        let original = if utxo.contract == submitted.contract {
            wasm.clone()
        } else {
            client.get_contract(utxo.contract).await?
        };
        anyhow::ensure!(
            <[u8; 32]>::from(Sha256::digest(&original)) == utxo.contract,
            "input contract digest mismatch"
        );
        let snapshot = apply_state(&original, &utxo.state)?;
        let contract = compile_contract(
            client,
            engine,
            wizer,
            &snapshot,
            &utxo.contract,
            &mut imports,
        )
        .await?;
        get_or_insert_program(&mut sources, &contract, &utxo.contract)
            .input_utxos
            .push((inputs.len(), utxo.instance.to_string()));
        let storage = storage_root(&contract, &utxo)?;
        inputs.push(InputUtxo {
            storage,
            methods: utxo
                .methods
                .iter()
                .map(|&(a, b, c, d)| MethodHash::from_u64_words([a, b, c, d]))
                .collect(),
        });
        input_exports.push((utxo.contract, utxo.instance));
        storage_contracts.entry(utxo.contract).or_insert(contract);
    }
    for (digest, import) in imports {
        anyhow::ensure!(
            <[u8; 32]>::from(Sha256::digest(&import.wasm)) == digest,
            "import contract digest mismatch"
        );
        if let Some(contract) = import.contract {
            get_or_insert_program(&mut sources, &contract, &digest).is_original_image = true;
            originals.insert(digest, contract.clone());
            storage_contracts.entry(digest).or_insert(contract);
        }
    }

    let mut outputs = Vec::with_capacity(transaction.outputs.len());
    for (output, (utxo, registrations)) in transaction.outputs.iter().zip(&submitted.outputs) {
        let utxo = *utxo;
        // Input UTXOs receive the first local IDs in transaction order.
        if let Some((original, export)) = input_exports.get(utxo as usize) {
            anyhow::ensure!(
                *original == output.contract && export == &output.instance,
                "surviving input changed its contract or UTXO export"
            );
            anyhow::ensure!(
                output.input == Some(utxo),
                "output does not continue the input it was proven to"
            );
        } else {
            anyhow::ensure!(
                output.input.is_none(),
                "output continues an input it was not proven to"
            );
            // A new output's proof must run a constructor of the contract and
            // UTXO export the ledger will record for it.
            let original = originals
                .get(&output.contract)
                .context("unknown contract of new output")?;
            get_or_insert_program(&mut sources, original, &output.contract)
                .new_utxos
                .push((utxo, output.instance.to_string()));
        }
        let contract = storage_contracts
            .get(&output.contract)
            .context("unknown output contract")?;
        let stored_methods: BTreeSet<_> = output
            .methods
            .iter()
            .map(|&(a, b, c, d)| MethodHash::from_u64_words([a, b, c, d]).0)
            .collect();
        anyhow::ensure!(
            stored_methods == registrations.iter().copied().collect(),
            "output method set mismatch"
        );
        let storage = storage_root(contract, output)?;
        outputs.push(OutputUtxo {
            utxo,
            methods: registrations.iter().copied().map(MethodHash).collect(),
            storage,
        });
    }
    let expected = prepare_verification(&sources, sizes)?;
    Ok((
        expected,
        TransactionStatement {
            input_tokens: Vec::new(),
            output_tokens: Vec::new(),
            signers: transaction.required_signers.clone(),
            entry,
            inputs,
            outputs,
        },
    ))
}
