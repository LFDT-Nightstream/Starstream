//! Joint transaction proofs against the public verifier. Each forgery rewrites the encoded proof as
//! its author could, and recomputes every value that the verifier compares with its own.

mod common;

use std::ops::{Index, IndexMut};
use std::time::Instant;

use minicbor::data::Type;
use minicbor::{Decoder, Encoder};
use sha2::{Digest as _, Sha256};
use starstream_interleaving_prover::{CoroutineId, TraceCommitments, transaction_commitment};
use starstream_interleaving_spec::{MethodHash, TransactionStatement};
use starstream_proving_runtime::{
    EncodedJointTransactionProof, EncodedTransactionProof, Engine, JointTransactionProver,
    TransactionProver, VerificationProgram, WasmSize, build_component_templates,
    decode_captured_execution, prepare_verification,
};

const SCRIPTS: [&str; 2] = ["other", "spend"];

const INSTANCES: usize = 0;
const METHODS: usize = 1;
const INTERLEAVING: usize = 2;
const ARGUMENT: usize = 3;

const COROUTINE: usize = 0;
const PROFILE: usize = 1;
const PROGRAM: usize = 2;
const ENTRY: usize = 3;
const LAST: usize = 4;
const STEPS: usize = 5;
const FINAL_RAM: usize = 6;

const PC: usize = 0;
const COMM_CHAIN: usize = 11;

const INTERLEAVING_STEPS: usize = 0;
const INTERLEAVING_STATE: usize = 1;
const INTERLEAVING_RAM: usize = 2;

/// An editable CBOR item. An array and a map with consecutive keys index alike.
#[derive(Clone, Debug, PartialEq)]
enum Item {
    Bool(bool),
    Null,
    Word(u64),
    Bytes(Vec<u8>),
    Array(Vec<Item>),
    Map(Vec<Item>),
}

impl Item {
    fn decode(bytes: &[u8]) -> Self {
        let mut decoder = Decoder::new(bytes);
        let item = Self::read(&mut decoder);
        assert_eq!(decoder.position(), bytes.len());
        item
    }

    fn read(d: &mut Decoder<'_>) -> Self {
        match d.datatype().unwrap() {
            Type::Bool => Self::Bool(d.bool().unwrap()),
            Type::Null => {
                d.null().unwrap();
                Self::Null
            }
            Type::Bytes => Self::Bytes(d.bytes().unwrap().to_vec()),
            Type::Array => {
                let len = d.array().unwrap().unwrap();
                Self::Array((0..len).map(|_| Self::read(d)).collect())
            }
            Type::Map => {
                let len = d.map().unwrap().unwrap();
                Self::Map(
                    (0..len)
                        .map(|key| {
                            assert_eq!(d.u64().unwrap(), key);
                            Self::read(d)
                        })
                        .collect(),
                )
            }
            _ => Self::Word(d.u64().unwrap()),
        }
    }

    fn encode(&self) -> Vec<u8> {
        let mut encoder = Encoder::new(Vec::new());
        self.write(&mut encoder);
        encoder.into_writer()
    }

    fn write(&self, e: &mut Encoder<Vec<u8>>) {
        match self {
            Self::Bool(value) => drop(e.bool(*value).unwrap()),
            Self::Null => drop(e.null().unwrap()),
            Self::Word(value) => drop(e.u64(*value).unwrap()),
            Self::Bytes(value) => drop(e.bytes(value).unwrap()),
            Self::Array(items) => {
                e.array(items.len() as u64).unwrap();
                items.iter().for_each(|item| item.write(e));
            }
            Self::Map(items) => {
                e.map(items.len() as u64).unwrap();
                for (key, item) in (0..).zip(items) {
                    e.u64(key).unwrap();
                    item.write(e);
                }
            }
        }
    }

    fn items(&mut self) -> &mut Vec<Item> {
        match self {
            Self::Array(items) | Self::Map(items) => items,
            item => panic!("{item:?} has no items"),
        }
    }

    fn word(&mut self) -> &mut u64 {
        match self {
            Self::Word(word) => word,
            item => panic!("{item:?} is not a word"),
        }
    }

    fn words(&self) -> Vec<u64> {
        match self {
            Self::Array(items) => items.iter().map(|item| *item.clone().word()).collect(),
            item => panic!("{item:?} is not an array"),
        }
    }

    fn of_words(words: impl IntoIterator<Item = u64>) -> Self {
        Self::Array(words.into_iter().map(Self::Word).collect())
    }
}

impl Index<usize> for Item {
    type Output = Item;
    fn index(&self, index: usize) -> &Item {
        match self {
            Self::Array(items) | Self::Map(items) => &items[index],
            item => panic!("{item:?} has no items"),
        }
    }
}

impl IndexMut<usize> for Item {
    fn index_mut(&mut self, index: usize) -> &mut Item {
        &mut self.items()[index]
    }
}

fn roots(proof: &Item) -> TraceCommitments {
    proof[INSTANCES]
        .clone()
        .items()
        .iter_mut()
        .map(|instance| {
            let coroutine = u32::try_from(*instance[COROUTINE].word()).unwrap();
            let root = instance[LAST][COMM_CHAIN].words();
            (coroutine, root.try_into().unwrap())
        })
        .collect()
}

/// Make the interleaving claim the commitment that the verifier computes from this proof.
fn claim_commitment(proof: &mut Item, statement: &TransactionStatement, at: usize) {
    let commitment = transaction_commitment(statement, &roots(proof)).unwrap();
    for (offset, word) in commitment.into_iter().enumerate() {
        *proof[INTERLEAVING][INTERLEAVING_STATE][at + offset].word() = word;
    }
}

struct Contract {
    wasm: Vec<u8>,
    digest: [u8; 32],
}

impl Contract {
    fn compile(source: &str) -> Self {
        let wasm = common::compile_component(source).unwrap();
        let digest = Sha256::digest(&wasm).into();
        Self { wasm, digest }
    }

    fn check(
        &self,
        verifier: &mut JointTransactionProver,
        proof: &Item,
        statement: &TransactionStatement,
    ) -> wasmtime::Result<()> {
        let encoded: EncodedJointTransactionProof = minicbor::decode(&proof.encode())?;
        let expected = prepare_verification(&[self.program()], encoded.circuit_sizes()?)?;
        verifier.verify(&encoded.decode_proof(&expected)?, &expected, statement)
    }

    fn program(&self) -> VerificationProgram<'_> {
        VerificationProgram {
            wasm: &self.wasm,
            coordination_exports: &SCRIPTS,
            contract_digest: &self.digest,
            is_original_image: true,
            input_utxos: &[],
            input_tokens: &[],
            new_utxos: &[],
            new_tokens: &[],
        }
    }

    fn entry(&self, export: &str) -> u32 {
        build_component_templates(&self.wasm, &SCRIPTS, &self.digest)
            .unwrap()
            .export_fref(export)
            .unwrap()
    }

    /// The ROM and initial RAM of this contract's program at `size`.
    fn images(&self, size: WasmSize) -> [Vec<u32>; 2] {
        let mut artifacts =
            pgl_wasm::extract_first_component_core_program_artifacts(&self.wasm).unwrap();
        artifacts.host_event_bindings =
            build_component_templates(&self.wasm, &SCRIPTS, &self.digest)
                .unwrap()
                .bindings;
        let mut preload = pgl_wasm::preload_from_program_artifacts(&artifacts);
        pgl_wasm::memory_semantics::preload_host_event_tables(
            &mut preload,
            &artifacts.host_event_bindings,
            &artifacts,
        );
        let program = size.application().unwrap().program(&preload).unwrap();
        let (rom, ram) = pgl_application::nebula::live::program_images(&program);
        [rom.to_vec(), ram.to_vec()]
    }
}

fn program_digest(images: &[Vec<u32>; 2]) -> Item {
    let mut hash = Sha256::new();
    hash.update(b"Starstream/program/v1");
    for image in images {
        hash.update((image.len() as u64).to_le_bytes());
        for word in image {
            hash.update(word.to_le_bytes());
        }
    }
    let digest: [u8; 32] = hash.finalize().into();
    let (words, _) = digest.as_chunks::<8>();
    Item::of_words(words.iter().map(|word| u64::from_le_bytes(*word)))
}

/// One surviving and one finished UTXO of the same type, and a second entry script.
fn source() -> String {
    let (contracts, _) = common::DISTINCT_UTXO_TYPES
        .split_once("script fn example()")
        .unwrap();
    format!(
        "{contracts}script fn spend() {{
            let a = FinishableCounter::new(10);
            let b = FinishableCounter::new(20);
            a.bump();
            b.finish();
        }}
        script fn other() {{
            let a = FinishableCounter::new(10);
        }}"
    )
}

const INVALID: &str = "the joint proof is invalid";
const UNFINISHED: &str = "the interleaving does not finish the expected transaction";

#[tokio::test]
#[ignore = "requires the trusted F′ package; run with --release --features proof-tests -- --ignored"]
async fn a_joint_proof_verifies_only_for_its_own_transaction() -> wasmtime::Result<()> {
    let contract = Contract::compile(&source());
    let (traced, registry) =
        common::trace_coordination_script_with_registry(&source(), "spend").await?;
    assert_eq!(traced.wasm, contract.wasm);
    let execution = decode_captured_execution(&registry, [])?;
    let statement = &execution.transaction.statement;
    let started = Instant::now();
    let (proof, _) = JointTransactionProver::default().prove(&registry, &execution)?;
    eprintln!("joint setup and proof: {:?}", started.elapsed());
    let bytes = minicbor::to_vec(proof.encode_proof()?)?;
    let honest = Item::decode(&bytes);
    assert_eq!(honest.encode(), bytes);
    eprintln!("{} joint proof bytes", bytes.len());
    drop(proof);

    let mut verifier = JointTransactionProver::default();
    contract.check(&mut verifier, &honest, statement)?;

    let commitment = transaction_commitment(statement, &roots(&honest))?;
    let at = honest[INTERLEAVING][INTERLEAVING_STATE]
        .words()
        .windows(4)
        .position(|words| words == commitment)
        .expect("the interleaving opens its commitment");
    let [coordinator, first, second] = [0, 1, 2];
    let ids = [
        CoroutineId::Coord(1),
        CoroutineId::Utxo(0),
        CoroutineId::Utxo(1),
    ]
    .map(|id| u64::from(id.encoded()));
    assert_eq!(roots(&honest).len(), ids.len());
    for (index, id) in ids.into_iter().enumerate() {
        assert_eq!(honest[INSTANCES][index][COROUTINE], Item::Word(id));
    }

    let mut rejects = |name: &str,
                       contract: &Contract,
                       proof: &Item,
                       statement: &TransactionStatement,
                       reason: &str| {
        let error = contract
            .check(&mut verifier, proof, statement)
            .expect_err(name);
        assert!(format!("{error:#}").contains(reason), "{name}: {error:#}");
        eprintln!("rejected {name}");
    };

    let changed = Contract {
        digest: contract.digest,
        ..Contract::compile(&source().replace("::new(20)", "::new(21)"))
    };
    let mut forged = honest.clone();
    for instance in forged[INSTANCES].items() {
        let size = [
            WasmSize::Micro,
            WasmSize::Small,
            WasmSize::Medium,
            WasmSize::Large,
        ][*instance[PROFILE].word() as usize];
        let images = contract.images(size);
        assert_eq!(instance[PROGRAM], program_digest(&images));
        let changed = changed.images(size);
        assert_ne!(images[0], changed[0]);
        assert_eq!(images[1], changed[1]);
        instance[PROGRAM] = program_digest(&changed);
    }
    rejects("program ROM", &changed, &forged, statement, INVALID);

    let mut forged = honest.clone();
    *forged[INSTANCES][coordinator][ENTRY].word() = contract.entry("other").into();
    rejects("initial state", &contract, &forged, statement, INVALID);

    type Edit = fn(&mut Item);
    let edits: [(&str, Edit); 7] = [
        ("WASM final state", |p| {
            *p[INSTANCES][1][LAST][PC].word() += 1;
        }),
        ("WASM final root", |p| {
            *p[INSTANCES][1][LAST][COMM_CHAIN][0].word() ^= 1;
        }),
        ("WASM final RAM", |p| {
            *p[INSTANCES][1][FINAL_RAM][0].word() ^= 1;
        }),
        ("WASM steps", |p| *p[INSTANCES][1][STEPS].word() += 1),
        ("interleaving final RAM", |p| {
            *p[INTERLEAVING][INTERLEAVING_RAM][0].word() ^= 1;
        }),
        ("interleaving steps", |p| {
            *p[INTERLEAVING][INTERLEAVING_STEPS].word() += 1;
        }),
        ("argument", |p| {
            let Item::Bytes(argument) = &mut p[ARGUMENT] else {
                panic!("missing argument")
            };
            *argument.last_mut().unwrap() ^= 1;
        }),
    ];
    for (name, edit) in edits {
        let mut forged = honest.clone();
        edit(&mut forged);
        claim_commitment(&mut forged, statement, at);
        rejects(name, &contract, &forged, statement, INVALID);
    }

    for method in 0..honest[METHODS].clone().items().len() {
        let mut forged = honest.clone();
        *forged[METHODS][method][7].word() ^= 1;
        let hash = MethodHash(
            honest[METHODS][method]
                .words()
                .into_iter()
                .map(|word| u32::try_from(word).unwrap())
                .collect::<Vec<_>>()
                .try_into()
                .unwrap(),
        );
        let stated = statement.outputs[0].methods.contains(&hash);
        rejects(
            if stated { "stated method" } else { "method" },
            &contract,
            &forged,
            statement,
            INVALID,
        );
    }
    let mut forged = honest.clone();
    forged[METHODS]
        .items()
        .push(Item::of_words([u64::from(u32::MAX); 8]));
    rejects("extra method", &contract, &forged, statement, INVALID);

    type StatementEdit = fn(&mut TransactionStatement);
    let fields: [(&str, StatementEdit); 5] = [
        ("entry script", |s| s.entry.script.0[0] ^= 1),
        ("entry arguments", |s| s.entry.arguments.0[0] ^= 1),
        ("output storage", |s| s.outputs[0].storage.0[0] ^= 1),
        ("output methods", |s| s.outputs[0].methods[0].0[0] ^= 1),
        ("signers", |s| s.signers.extend([7])),
    ];
    for (name, edit) in fields {
        let mut other = statement.clone();
        edit(&mut other);
        assert_ne!(&other, statement);
        let mut forged = honest.clone();
        claim_commitment(&mut forged, &other, at);
        rejects(name, &contract, &forged, &other, INVALID);
    }
    let mut other = statement.clone();
    other.outputs[0].storage.0[0] ^= 1;
    rejects("stale commitment", &contract, &honest, &other, UNFINISHED);
    let mut other = statement.clone();
    other.entry.resource_ids[0] = CoroutineId::Utxo(0).encoded();
    assert!(transaction_commitment(&other, &roots(&honest)).is_err());
    rejects(
        "entry resource without an input",
        &contract,
        &honest,
        &other,
        UNFINISHED,
    );

    let mut forged = honest.clone();
    forged[INSTANCES].items().swap(first, second);
    claim_commitment(&mut forged, statement, at);
    rejects("run order", &contract, &forged, statement, INVALID);
    let mut forged = honest.clone();
    *forged[INSTANCES][first][COROUTINE].word() = ids[second];
    *forged[INSTANCES][second][COROUTINE].word() = ids[first];
    claim_commitment(&mut forged, statement, at);
    rejects("coroutine order", &contract, &forged, statement, INVALID);

    let mut forged = honest.clone();
    forged[INSTANCES].items().pop();
    claim_commitment(&mut forged, statement, at);
    rejects("missing run", &contract, &forged, statement, INVALID);

    let mut forged = honest.clone();
    let mut copy = forged[INSTANCES][second].clone();
    forged[INSTANCES].items().push(copy.clone());
    rejects(
        "repeated coroutine",
        &contract,
        &forged,
        statement,
        "two instances claim the same coroutine",
    );
    *copy[COROUTINE].word() = CoroutineId::Utxo(2).encoded().into();
    *forged[INSTANCES].items().last_mut().unwrap() = copy;
    claim_commitment(&mut forged, statement, at);
    rejects("duplicated run", &contract, &forged, statement, INVALID);

    let mut independent = TransactionProver::new(Engine::Optimized);
    let (proof, _) = independent.prove(&registry, &execution)?;
    let independent_bytes = minicbor::to_vec(proof.encode_proof()?)?;
    drop(proof);
    assert!(minicbor::decode::<EncodedTransactionProof>(&bytes).is_err());
    assert!(minicbor::decode::<EncodedJointTransactionProof>(&independent_bytes).is_err());

    // The independent proof of the same transaction supplies the correct RAM commitments, so only
    // the arguments are of the other kind.
    const WASM_PROOF: usize = 5;
    const WASM_ARGUMENT: usize = 2;
    const INTERLEAVING_ARGUMENT: usize = 3;
    let nested = |item: &Item| match item {
        Item::Bytes(bytes) => Item::decode(bytes),
        item => panic!("{item:?} is not an encoded proof"),
    };
    let independent_proof = Item::decode(&independent_bytes);
    let expected = prepare_verification(
        &[contract.program()],
        minicbor::decode::<EncodedTransactionProof>(&independent_bytes)?.circuit_sizes()?,
    )?;
    let mut check = |proof: &Item| {
        let encoded: EncodedTransactionProof = minicbor::decode(&proof.encode())?;
        independent.verify(&encoded.decode_proof(&expected)?, &expected, statement)
    };
    check(&independent_proof)?;
    let mut disguised = independent_proof.clone();
    for instance in disguised[INSTANCES].items() {
        let mut proof = nested(&instance[WASM_PROOF]);
        proof[WASM_ARGUMENT] = honest[ARGUMENT].clone();
        instance[WASM_PROOF] = Item::Bytes(proof.encode());
    }
    let mut interleaving = nested(&disguised[INTERLEAVING]);
    interleaving[INTERLEAVING_ARGUMENT] = honest[ARGUMENT].clone();
    let interleaving = Item::Bytes(interleaving.encode());
    let mut only_interleaving = independent_proof.clone();
    only_interleaving[INTERLEAVING] = interleaving.clone();
    disguised[INTERLEAVING] = interleaving;
    for (proof, reason) in [
        (disguised, "instance 0 has an invalid proof"),
        (only_interleaving, "the interleaving proof is invalid"),
    ] {
        let error = check(&proof).expect_err("a joint argument in an independent proof");
        assert!(format!("{error:#}").contains(reason), "{error:#}");
    }

    let interleaving = nested(&independent_proof[INTERLEAVING]);
    let coordinator = nested(&independent_proof[INSTANCES][coordinator][WASM_PROOF]);
    for argument in [
        &interleaving[INTERLEAVING_ARGUMENT],
        &coordinator[WASM_ARGUMENT],
    ] {
        let mut forged = honest.clone();
        forged[ARGUMENT] = argument.clone();
        rejects(
            "independent argument",
            &contract,
            &forged,
            statement,
            INVALID,
        );
    }
    Ok(())
}
