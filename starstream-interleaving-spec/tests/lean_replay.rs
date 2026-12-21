#![cfg(feature = "lean")]

use starstream_interleaving_spec::{
    FIELD_MODULUS, MethodHash, ResourceArguments, ResourceHandle, StarstreamValue, Step,
    StorageKind, Trace,
    lean::{Verdict, replay},
};

const UNIT: StarstreamValue = StarstreamValue::UNIT_VALUE;

#[test]
#[ignore = "requires lake build replay in spec/"]
fn minted_token_attaches_through_an_alias() {
    let script = MethodHash([u32::MAX; 8]);
    let constructor = MethodHash([2; 8]);
    let owner = ResourceHandle(7);
    let token = ResourceHandle(8);
    let alias = ResourceHandle(9);
    let mut trace = Trace::new([
        Step::SetStorage {
            kind: StorageKind::Utxo,
            storage: StarstreamValue([FIELD_MODULUS - 1, 0, 0, 0]),
            entry_handle: owner,
        },
        Step::PreloadMethod {
            method: MethodHash([3; 8]),
        },
        Step::BeginExecution {
            resource_ids: [1, 0, 0, 0],
            script,
            arguments: UNIT,
        },
        Step::EnterCall {
            resources: ResourceArguments {
                kinds: 1,
                handles: [owner.0, 0, 0, 0],
            },
            method: script,
            arguments: UNIT,
        },
        Step::Mint {
            constructor,
            arguments: UNIT,
        },
        Step::EnterMint {
            constructor,
            arguments: UNIT,
            token_type_id: 42,
        },
        Step::Return {
            result: UNIT.into(),
        },
        Step::ReceiveNewResourceHandle {
            resource: token.into(),
        },
        Step::Upcast {
            source: token,
            result: alias.into(),
        },
        Step::Attach {
            token: alias,
            destination: owner,
        },
        Step::EnterAttach {
            destination: ResourceHandle(0),
            token_type_id: 42,
        },
        Step::Return {
            result: UNIT.into(),
        },
        Step::ReceiveCallResult {
            result: UNIT.into(),
        },
        Step::Return {
            result: UNIT.into(),
        },
    ]);
    assert_eq!(replay(&trace, None).unwrap(), Verdict::Accepted);
    #[cfg(feature = "compare-specs")]
    starstream_interleaving_spec::QuintVerifier::new()
        .unwrap()
        .verify(&trace)
        .unwrap();

    trace.0.pop();
    assert_eq!(replay(&trace, None).unwrap(), Verdict::Incomplete);
    let Step::SetStorage { storage, .. } = &mut trace.0[0] else {
        unreachable!()
    };
    storage.0[0] = FIELD_MODULUS;
    assert_eq!(replay(&trace, None).unwrap(), Verdict::RejectedStep(0));
}

#[test]
#[ignore = "requires lake build replay in spec/"]
fn transaction_preserves_full_width_signer_keys() {
    let script = Trace::new([
        Step::EnterCall {
            resources: ResourceArguments::EMPTY,
            method: MethodHash([1; 8]),
            arguments: UNIT,
        },
        Step::AssertSignedBy { key: u64::MAX },
        Step::Return {
            result: UNIT.into(),
        },
    ]);
    let mut tx =
        starstream_interleaving_spec::interleaver::interleave_transaction(&[script]).unwrap();
    #[cfg(feature = "compare-specs")]
    starstream_interleaving_spec::QuintVerifier::new()
        .unwrap()
        .verify_transaction(&tx.trace, &tx.statement)
        .unwrap();
    assert_eq!(
        replay(&tx.trace, Some(&tx.statement)).unwrap(),
        Verdict::Accepted
    );

    // Adjacent u64 values must remain distinguishable across JSON.
    tx.statement.signers = [u64::MAX - 1].into();
    assert_eq!(
        replay(&tx.trace, Some(&tx.statement)).unwrap(),
        Verdict::RejectedStep(2)
    );
}
