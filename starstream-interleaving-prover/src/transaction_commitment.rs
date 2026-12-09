//! Transaction-only chain: inputs/preloads, entry call, UTXO outputs/ABIs, token outputs, coordinators, finish.
//! Records have distinct tags and fixed lengths, padded to eight-field blocks.
//! Roots are transaction data, not persistent ledger storage. ABI duplicates stay.
//! The proving API binds the expected final digest.
//! Nebula binds memory consistency and the verifier-owned initial memory image.
use neo_math::F;
use p3_field::{PrimeCharacteristicRing, PrimeField64};
use starstream_interleaving_spec::TransactionStatement;

use crate::{
    Error, TraceCommitments, Unsatisfied, ccs::layout::*, ivc_state::CoroutineId, opcode::Opcode,
};

// 32-bit tag: ASCII "ST" in the high two bytes, record kind in the low two bytes.
const RECORD_PREFIX: u64 = ((b'S' as u64) << 24) | ((b'T' as u64) << 16);
const INPUT: u64 = RECORD_PREFIX | 1;
const INPUT_METHOD: u64 = RECORD_PREFIX | 2;
const OUTPUT: u64 = RECORD_PREFIX | 3;
const OUTPUT_METHOD: u64 = RECORD_PREFIX | 4;
const CONSUMED: u64 = RECORD_PREFIX | 5;
const COORDINATOR: u64 = RECORD_PREFIX | 6;
const FINISH: u64 = RECORD_PREFIX | 7;
const ENTRY: u64 = RECORD_PREFIX | 8;
const OUTPUT_TOKEN: u64 = RECORD_PREFIX | 9;

pub(crate) fn schema(op: Opcode) -> Vec<(usize, F)> {
    let (tag, columns): (_, Vec<usize>) = match op {
        Opcode::SetStorage => (
            INPUT,
            std::iter::once(COL_BOUNDARY_COROUTINE_ID)
                .chain(COL_ARGUMENT_ROOT)
                .collect(),
        ),
        Opcode::PreloadMethod => (INPUT_METHOD, COL_METHOD_HASH_VALUE.to_vec()),
        Opcode::BeginExecution => (
            ENTRY,
            COL_METHOD_HASH_VALUE
                .into_iter()
                .chain(COL_ARGUMENT_ROOT)
                .chain(COL_PENDING_RESOURCES_AFTER)
                .collect(),
        ),
        Opcode::GetStorage => (
            OUTPUT,
            std::iter::once(COL_BOUNDARY_COROUTINE_ID)
                .chain(COL_RESULT_ROOT)
                .chain(COL_OUT)
                .collect(),
        ),
        Opcode::GetTokenStorage => (
            OUTPUT_TOKEN,
            [COL_BOUNDARY_COROUTINE_ID, COL_OUTPUT_TOKEN_OWNER]
                .into_iter()
                .chain(COL_RESULT_ROOT)
                .chain(COL_OUT)
                .collect(),
        ),
        Opcode::ReadAbi => (OUTPUT_METHOD, COL_METHOD_HASH_VALUE.to_vec()),
        Opcode::SkipConsumed => (
            CONSUMED,
            std::iter::once(COL_BOUNDARY_COROUTINE_ID)
                .chain(COL_IN)
                .collect(),
        ),
        Opcode::FinalizeCoordinator => (
            COORDINATOR,
            std::iter::once(COL_EVENT_OWNER).chain(COL_IN).collect(),
        ),
        Opcode::FinishTransaction => (FINISH, vec![]),
        _ => return vec![],
    };
    std::iter::once((COL_ONE, F::new(tag)))
        .chain(columns.into_iter().map(|c| (c, F::ONE)))
        .collect()
}

fn absorb(mut chain: [F; 4], words: &[F]) -> [F; 4] {
    for chunk in words.chunks(8) {
        let mut block = [F::ZERO; 8];
        block[..chunk.len()].copy_from_slice(chunk);
        chain = neo_application::event_commitment::commit_block(chain, block);
    }
    chain
}

/// Compute the verifier's transaction digest from ledger inputs, the entry
/// script call, and proposed outputs/instance roots. All allocated UTXOs (including consumed ones),
/// tokens and coordinators must be represented, each as a contiguous range: UTXOs and tokens from 0, coordinators from
/// Coord(1), the entry script. Coord(0) is the transaction context and has no trace.
pub fn transaction_commitment(
    statement: &TransactionStatement,
    roots: &TraceCommitments,
) -> Result<[u64; 4], Error> {
    let reject = || Error::from(Unsatisfied::TransactionCommitment);
    let canonical = |values: &[u64]| -> Result<Vec<F>, Error> {
        values
            .iter()
            .map(|&x| {
                if x < F::ORDER_U64 {
                    Ok(F::new(x))
                } else {
                    Err(reject())
                }
            })
            .collect()
    };
    crate::transaction::check_token_records(statement)?;
    for &packed in roots.keys() {
        match CoroutineId::from_packed(packed) {
            Some(CoroutineId::Token(i)) if (i as usize) < statement.output_tokens.len() => {}
            Some(CoroutineId::Coord(_) | CoroutineId::Utxo(_)) => {}
            _ => return Err(reject()),
        }
    }
    let coordinators =
        roots
            .iter()
            .filter_map(|(&packed, root)| match CoroutineId::from_packed(packed) {
                Some(id @ CoroutineId::Coord(_)) => Some((id, root)),
                _ => None,
            });
    // The map iterates in packed-id order, which is allocation order.
    let mut ids = coordinators.clone().map(|(id, _)| id).peekable();
    if ids.peek().is_none()
        || ids
            .zip(1..)
            .any(|(id, expected)| id != CoroutineId::Coord(expected))
    {
        return Err(reject());
    }
    let mut chain = [F::ZERO; 4];
    let mut record = |tag: u64, values: Vec<F>| {
        chain = absorb(
            chain,
            &std::iter::once(F::new(tag))
                .chain(values)
                .collect::<Vec<_>>(),
        );
    };
    for (id, input) in statement.inputs.iter().enumerate() {
        let id = u32::try_from(id).map_err(|_| reject())?;
        let packed = CoroutineId::Utxo(id).checked_encoded().ok_or_else(reject)?;
        record(
            INPUT,
            std::iter::once(F::new(u64::from(packed)))
                .chain(canonical(&input.storage.0)?)
                .collect(),
        );
        for method in &input.methods {
            record(
                INPUT_METHOD,
                method.0.map(|x| F::new(u64::from(x))).to_vec(),
            );
        }
    }
    for (index, input) in statement.input_tokens.iter().enumerate() {
        let id = CoroutineId::Token(u32::try_from(index).map_err(|_| reject())?);
        let packed = id.checked_encoded().ok_or_else(reject)?;
        record(
            INPUT,
            std::iter::once(F::from_u32(packed))
                .chain(canonical(&input.storage.0)?)
                .collect(),
        );
    }
    for &id in &statement.entry.resource_ids {
        match CoroutineId::from_packed(id) {
            _ if id == 0 => {}
            Some(CoroutineId::Utxo(i)) if (i as usize) < statement.inputs.len() => {}
            Some(CoroutineId::Token(i)) if (i as usize) < statement.input_tokens.len() => {}
            _ => return Err(reject()),
        }
    }
    record(
        ENTRY,
        statement
            .entry
            .script
            .0
            .map(|x| F::new(u64::from(x)))
            .into_iter()
            .chain(canonical(&statement.entry.arguments.0)?)
            .chain(statement.entry.resource_ids.map(F::from_u32))
            .collect(),
    );
    let mut outputs = statement.outputs.iter().peekable();
    let mut next_utxo = 0u64;
    let utxos = roots
        .iter()
        .filter_map(|(&packed, root)| match CoroutineId::from_packed(packed) {
            Some(CoroutineId::Utxo(id)) => Some((id, root)),
            _ => None,
        });
    for (id, root) in utxos {
        if u64::from(id) != next_utxo {
            return Err(reject());
        }
        if outputs
            .peek()
            .is_some_and(|o| u64::from(o.utxo) == next_utxo)
        {
            let out = outputs.next().unwrap();
            record(
                OUTPUT,
                std::iter::once(CoroutineId::Utxo(id).field())
                    .chain(canonical(&out.storage.0)?)
                    .chain(canonical(root)?)
                    .collect(),
            );
            for method in &out.methods {
                record(
                    OUTPUT_METHOD,
                    method.0.map(|x| F::new(u64::from(x))).to_vec(),
                );
            }
        } else {
            record(
                CONSUMED,
                std::iter::once(CoroutineId::Utxo(id).field())
                    .chain(canonical(root)?)
                    .collect(),
            );
        }
        next_utxo += 1;
    }
    if outputs.next().is_some() || statement.inputs.len() as u64 > next_utxo {
        return Err(reject());
    }
    for output in &statement.output_tokens {
        let token = CoroutineId::Token(output.token)
            .checked_encoded()
            .ok_or_else(reject)?;
        let owner = CoroutineId::Utxo(output.owner)
            .checked_encoded()
            .ok_or_else(reject)?;
        let root = roots.get(&token).ok_or_else(reject)?;
        record(
            OUTPUT_TOKEN,
            [F::from_u32(token), F::from_u32(owner)]
                .into_iter()
                .chain(canonical(&output.storage.0)?)
                .chain(canonical(root)?)
                .collect(),
        );
    }
    for (id, root) in coordinators {
        record(
            COORDINATOR,
            std::iter::once(id.field())
                .chain(canonical(root)?)
                .collect(),
        );
    }
    record(FINISH, vec![]);
    Ok(chain.map(|x| x.as_canonical_u64()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Unsatisfied;
    use starstream_interleaving_spec::{InputUtxo, MethodHash, OutputUtxo, StarstreamValue};

    #[test]
    fn empty_transaction_frames_coordinator_and_finish() {
        let root = [11, 12, 13, 14];
        let roots = TraceCommitments::from([(CoroutineId::Coord(1).encoded(), root)]);
        // The entry record spans two blocks: tag and seven script limbs, then
        // the last limb and the argument root.
        let statement = TransactionStatement {
            input_tokens: Vec::new(),
            output_tokens: Vec::new(),
            signers: Default::default(),
            entry: starstream_interleaving_spec::EntryCall {
                resource_ids: [0; 4],
                script: MethodHash([1, 2, 3, 4, 5, 6, 7, 8]),
                arguments: StarstreamValue([21, 22, 23, 24]),
            },
            inputs: vec![],
            outputs: vec![],
        };
        let chain = neo_application::event_commitment::commit_block(
            [F::ZERO; 4],
            [ENTRY, 1, 2, 3, 4, 5, 6, 7].map(F::new),
        );
        let chain = neo_application::event_commitment::commit_block(
            chain,
            [8, 21, 22, 23, 24, 0, 0, 0].map(F::new),
        );
        let chain = neo_application::event_commitment::commit_block(chain, [0; 8].map(F::new));
        let chain = neo_application::event_commitment::commit_block(
            chain,
            [COORDINATOR, 4, 11, 12, 13, 14, 0, 0].map(F::new),
        );
        let expected = neo_application::event_commitment::commit_block(
            chain,
            [FINISH, 0, 0, 0, 0, 0, 0, 0].map(F::new),
        );
        assert_eq!(
            transaction_commitment(&statement, &roots).unwrap(),
            expected.map(|x| x.as_canonical_u64())
        );
    }

    #[test]
    fn digest_binds_roots_storage_order_duplicates_and_input_framing() {
        let a = MethodHash([1; 8]);
        let b = MethodHash([2; 8]);
        let input = |methods| InputUtxo {
            storage: StarstreamValue::UNIT_VALUE,
            methods,
        };
        let statement = TransactionStatement {
            input_tokens: Vec::new(),
            output_tokens: Vec::new(),
            signers: Default::default(),
            entry: starstream_interleaving_spec::EntryCall {
                resource_ids: [0; 4],
                script: a,
                arguments: StarstreamValue::UNIT_VALUE,
            },
            inputs: vec![input(vec![a, b]), input(vec![a])],
            outputs: vec![OutputUtxo {
                utxo: 0,
                storage: StarstreamValue([5; 4]),
                methods: vec![a, b, a],
            }],
        };
        // UTXO 1 is consumed but its root must still contribute.
        let roots = TraceCommitments::from([
            (CoroutineId::Utxo(0).encoded(), [1; 4]),
            (CoroutineId::Coord(1).encoded(), [2; 4]),
            (CoroutineId::Utxo(1).encoded(), [3; 4]),
        ]);
        let digest = transaction_commitment(&statement, &roots).unwrap();
        for id in roots.keys() {
            let mut changed = roots.clone();
            changed.get_mut(id).unwrap()[0] += 1;
            assert_ne!(
                digest,
                transaction_commitment(&statement, &changed).unwrap()
            );
        }
        let mut variants = vec![];
        let mut changed = statement.clone();
        changed.inputs[0].methods.pop();
        changed.inputs[1].methods.insert(0, b); // same flat sequence, different framing
        variants.push(changed);
        let mut changed = statement.clone();
        changed.outputs[0].methods.swap(0, 1);
        variants.push(changed);
        let mut changed = statement.clone();
        changed.outputs[0].methods.pop();
        variants.push(changed);
        let mut changed = statement.clone();
        changed.outputs[0].storage.0[0] += 1;
        variants.push(changed);
        let mut changed = statement.clone();
        changed.inputs[0].storage.0[0] += 1;
        variants.push(changed);
        let mut changed = statement.clone();
        changed.entry.script = b;
        variants.push(changed);
        let mut changed = statement.clone();
        changed.entry.arguments.0[3] += 1;
        variants.push(changed);
        for changed in variants {
            assert_ne!(digest, transaction_commitment(&changed, &roots).unwrap());
        }
        // Called scripts follow the entry script, and each root is bound.
        let mut called = roots.clone();
        called.insert(CoroutineId::Coord(2).encoded(), [0; 4]);
        let with_callee = transaction_commitment(&statement, &called).unwrap();
        assert_ne!(digest, with_callee);
        called.get_mut(&CoroutineId::Coord(2).encoded()).unwrap()[0] += 1;
        assert_ne!(
            with_callee,
            transaction_commitment(&statement, &called).unwrap()
        );
        // Coordinators are a contiguous range from Coord(1): the transaction
        // context has no trace, and an allocated instance cannot be left out.
        for id in [CoroutineId::Coord(0), CoroutineId::Coord(3)] {
            let mut changed = roots.clone();
            changed.insert(id.encoded(), [0; 4]);
            assert!(transaction_commitment(&statement, &changed).is_err());
        }
        for packed in [CoroutineId::Token(0).encoded(), 3] {
            let mut changed = roots.clone();
            changed.insert(packed, [0; 4]);
            assert!(transaction_commitment(&statement, &changed).is_err());
        }
        called.remove(&CoroutineId::Coord(1).encoded());
        assert!(transaction_commitment(&statement, &called).is_err());
        let mut missing = roots.clone();
        missing.remove(&CoroutineId::Coord(1).encoded());
        assert!(transaction_commitment(&statement, &missing).is_err());
        let mut noncanonical = roots.clone();
        noncanonical
            .get_mut(&CoroutineId::Coord(1).encoded())
            .unwrap()[0] = F::ORDER_U64;
        assert!(transaction_commitment(&statement, &noncanonical).is_err());
    }

    fn method(words: [u32; 8]) -> MethodHash {
        MethodHash(words)
    }

    const AUTHORIZED_AMOUNT_STORAGE: [u64; 4] = [
        8318236051848862923,
        11986524597562318731,
        18107866486715515387,
        3639939225684761970,
    ];
    const AMOUNT_METHOD: [u32; 8] = [
        1557739727, 2635951004, 1304438097, 4115506497, 1290741623, 374423547, 738067110, 324800805,
    ];
    const AUTHORIZE_METHOD: [u32; 8] = [
        4281551606, 293716872, 2995166582, 4150825319, 2815077325, 3138175689, 973777489, 394750544,
    ];

    /// The create transaction of `authorized_amount_transactions_prove_and_verify`, with the roots
    /// Starstream exported at Nightstream `e57744b` (`create/transaction.json`). The commitment is
    /// what `transaction_commitment` gave these at Starstream `706e6a18` with the old Nightstream
    /// crates' Poseidon2.
    fn create() -> (TransactionStatement, TraceCommitments, [u64; 4]) {
        let statement = TransactionStatement {
            input_tokens: Vec::new(),
            output_tokens: Vec::new(),
            signers: Default::default(),
            entry: starstream_interleaving_spec::EntryCall {
                resource_ids: [0; 4],
                script: method([
                    1975140930, 2088363901, 79327803, 1773094589, 684867953, 1590808268, 592558146,
                    1202656320,
                ]),
                arguments: StarstreamValue([0; 4]),
            },
            inputs: vec![],
            outputs: vec![OutputUtxo {
                utxo: 0,
                storage: StarstreamValue(AUTHORIZED_AMOUNT_STORAGE),
                methods: vec![method(AMOUNT_METHOD), method(AUTHORIZE_METHOD)],
            }],
        };
        let roots = TraceCommitments::from([
            (
                CoroutineId::Utxo(0).encoded(),
                [
                    12319345373322584725,
                    14092653026316691040,
                    5915400900505381597,
                    17680289261229485099,
                ],
            ),
            (
                CoroutineId::Coord(1).encoded(),
                [
                    5318943673827943977,
                    14534405942167268039,
                    18144991381837721833,
                    6192123786568040248,
                ],
            ),
        ]);
        let commitment = [
            16515802726994831619,
            9145167574428330991,
            4147982740857324919,
            13603745655006807598,
        ];
        (statement, roots, commitment)
    }

    /// The spend transaction of the same test (`spend/transaction.json`): it consumes the UTXO
    /// and leaves none.
    fn spend() -> (TransactionStatement, TraceCommitments, [u64; 4]) {
        let statement = TransactionStatement {
            input_tokens: Vec::new(),
            output_tokens: Vec::new(),
            signers: Default::default(),
            entry: starstream_interleaving_spec::EntryCall {
                resource_ids: [0; 4],
                script: method([
                    650832985, 1906552054, 2482870284, 984141927, 1979222035, 1679982220,
                    4164379053, 3567376584,
                ]),
                arguments: StarstreamValue([1, 0, 0, 0]),
            },
            inputs: vec![InputUtxo {
                storage: StarstreamValue(AUTHORIZED_AMOUNT_STORAGE),
                methods: vec![method(AUTHORIZE_METHOD), method(AMOUNT_METHOD)],
            }],
            outputs: vec![],
        };
        let roots = TraceCommitments::from([
            (
                CoroutineId::Utxo(0).encoded(),
                [
                    10166415445334557758,
                    890008670213043657,
                    3522007349830935193,
                    11719601447383609101,
                ],
            ),
            (
                CoroutineId::Coord(1).encoded(),
                [
                    12105808794731286248,
                    12907377256248707698,
                    10835146922412377835,
                    4883279998144711126,
                ],
            ),
        ]);
        let commitment = [
            13284048979099087457,
            7740125685481288531,
            14541229316710747044,
            12011067136297722509,
        ];
        (statement, roots, commitment)
    }

    #[test]
    fn commitment_is_the_known_answer() {
        for (statement, roots, commitment) in [create(), spend()] {
            assert_eq!(
                transaction_commitment(&statement, &roots).unwrap(),
                commitment
            );
        }
    }

    #[test]
    fn commitment_refuses_roots_the_statement_does_not_frame() {
        let (statement, roots, _) = create();
        let utxo = CoroutineId::Utxo(0).encoded();
        let coordinator = CoroutineId::Coord(1).encoded();
        let without = |packed: u32| {
            let mut roots = roots.clone();
            roots.remove(&packed);
            roots
        };
        let refused = |statement: &TransactionStatement, roots: &TraceCommitments| {
            matches!(
                transaction_commitment(statement, roots),
                Err(Error::Unsatisfied(Unsatisfied::TransactionCommitment))
            )
        };
        assert!(refused(&statement, &without(coordinator)), "no coordinator");
        let mut moved = without(coordinator);
        moved.insert(CoroutineId::Coord(2).encoded(), roots[&coordinator]);
        assert!(
            refused(&statement, &moved),
            "coordinators not from Coord(1)"
        );
        assert!(
            refused(&statement, &without(utxo)),
            "an output with no UTXO"
        );
        let mut gap = roots.clone();
        gap.insert(CoroutineId::Utxo(2).encoded(), roots[&utxo]);
        assert!(refused(&statement, &gap), "UTXO ids not contiguous");
        let mut wide = statement.clone();
        wide.outputs[0].storage.0[0] = u64::MAX;
        assert!(refused(&wide, &roots), "a storage word past q");
        let (spend, spend_roots, _) = spend();
        let coordinator_only = TraceCommitments::from([(coordinator, spend_roots[&coordinator])]);
        assert!(refused(&spend, &coordinator_only), "an input with no UTXO");
    }
}
