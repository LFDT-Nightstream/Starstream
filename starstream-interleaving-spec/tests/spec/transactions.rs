use super::*;
use starstream_interleaving_spec::{
    EntryCall, InputToken, InputUtxo, OutputToken, OutputUtxo, StorageKind,
};

const GET: Step = GetStorage { storage: Out(UNIT) };
const FINALIZE: [Step; 2] = [FinalizeCoordinator, FinishTransaction];

fn load(storage: StarstreamValue) -> Step {
    SetStorage {
        kind: StorageKind::Utxo,
        storage,
        entry_handle: ResourceHandle(0),
    }
}

fn load_token() -> Step {
    SetStorage {
        kind: StorageKind::Token { token_type_id: 3 },
        storage: UNIT,
        entry_handle: ResourceHandle(8),
    }
}

fn preload(method: MethodHash) -> Step {
    PreloadMethod { method }
}

fn read(method: MethodHash) -> Step {
    ReadAbi { method }
}

fn bind(kinds: u8, handles: [u32; 4]) -> Step {
    EnterCall {
        method: ENTRY,
        arguments: UNIT,
        resources: ResourceArguments { kinds, handles },
    }
}

fn empty_statement() -> TransactionStatement {
    TransactionStatement {
        entry: EntryCall {
            script: ENTRY,
            arguments: UNIT,
            resource_ids: [0; 4],
        },
        inputs: vec![],
        outputs: vec![],
        input_tokens: vec![],
        output_tokens: vec![],
        signers: Default::default(),
    }
}

fn abi_statement(inputs: &[MethodHash], outputs: &[MethodHash]) -> TransactionStatement {
    let mut tx = empty_statement();
    tx.entry.resource_ids[0] = 1;
    tx.inputs.push(InputUtxo {
        storage: UNIT,
        methods: inputs.to_vec(),
    });
    tx.outputs.push(OutputUtxo {
        utxo: 0,
        storage: UNIT,
        methods: outputs.to_vec(),
    });
    tx
}

fn payment_statement() -> TransactionStatement {
    let mut tx = abi_statement(&[METHOD], &[METHOD]);
    tx.entry.resource_ids[1] = 2;
    tx.input_tokens.push(InputToken {
        owner: 0,
        storage: UNIT,
    });
    tx.output_tokens.push(OutputToken {
        token: 0,
        owner: 0,
        storage: UNIT,
    });
    tx
}

fn loaded(methods: &[MethodHash]) -> Vec<Step> {
    let mut steps = vec![load(UNIT)];
    steps.extend(methods.iter().copied().map(preload));
    steps.extend([begin(ENTRY, UNIT, [1, 0, 0, 0]), bind(1, [0; 4])]);
    steps
}

fn roundtrip(methods: &[MethodHash]) -> Vec<Step> {
    let mut steps = loaded(methods);
    steps.extend([RETURN, GET]);
    steps.extend(methods.iter().copied().map(read));
    steps.extend(FINALIZE);
    steps
}

#[test]
#[ignore = "requires Lean replay"]
fn statement_binds_input_abi_including_order_and_duplicates() {
    use Verdict::*;
    check(
        roundtrip(&[METHOD]),
        Some(&abi_statement(&[METHOD], &[METHOD])),
        Accepted,
    );
    check(
        roundtrip(&[METHOD, METHOD]),
        Some(&abi_statement(&[METHOD, METHOD], &[METHOD, METHOD])),
        Accepted,
    );
    for (actual, expected) in [
        (&[METHOD][..], &[METHOD, OTHER][..]),
        (&[OTHER, METHOD], &[METHOD, OTHER]),
        (&[METHOD, OTHER], &[METHOD]),
    ] {
        check(
            roundtrip(actual),
            Some(&abi_statement(expected, actual)),
            Incomplete,
        );
    }
}

#[test]
#[ignore = "requires Lean replay"]
fn yield_updates_method_membership_and_preserves_input_abi() {
    let has = |method, present| HasMethod {
        resource: ResourceHandle(0),
        method,
        present: Out(present),
    };
    let mut steps = loaded(&[METHOD]);
    steps.extend([
        has(METHOD, true),
        has(OTHER, false),
        call(0, METHOD, UNIT),
        enter(METHOD, UNIT),
        YieldBegin,
        register(OTHER),
        RETURN,
        RECEIVE,
        has(METHOD, false),
        has(OTHER, true),
    ]);
    rejects(steps.clone(), has(METHOD, true));
    steps.extend([RETURN, GET, read(OTHER)]);
    steps.extend(FINALIZE);
    check(
        steps,
        Some(&abi_statement(&[METHOD], &[OTHER])),
        Verdict::Accepted,
    );
}

#[test]
#[ignore = "requires Lean replay"]
fn multiple_inputs_have_distinct_handles_and_abis() {
    let first = StarstreamValue([11, 12, 13, 14]);
    let second = StarstreamValue([21, 22, 23, 24]);
    let mut tx = empty_statement();
    tx.entry.resource_ids = [1, 5, 0, 0];
    for (utxo, storage, method) in [(0, first.clone(), METHOD), (1, second.clone(), OTHER)] {
        tx.inputs.push(InputUtxo {
            storage: storage.clone(),
            methods: vec![method],
        });
        tx.outputs.push(OutputUtxo {
            utxo,
            storage,
            methods: vec![method],
        });
    }
    let steps = vec![
        load(first.clone()),
        preload(METHOD),
        load(second.clone()),
        preload(OTHER),
        begin(ENTRY, UNIT, [1, 5, 0, 0]),
        bind(5, [7, 8, 0, 0]),
        call(7, METHOD, UNIT),
        enter(METHOD, UNIT),
        RETURN,
        RECEIVE,
        call(8, OTHER, UNIT),
        enter(OTHER, UNIT),
        RETURN,
        RECEIVE,
        RETURN,
        GetStorage {
            storage: Out(first),
        },
        read(METHOD),
        GetStorage {
            storage: Out(second),
        },
        read(OTHER),
        FinalizeCoordinator,
        FinishTransaction,
    ];
    check(steps, Some(&tx), Verdict::Accepted);
}

#[test]
#[ignore = "requires Lean replay"]
fn entry_rejects_unloaded_gapped_and_reused_resources() {
    rejects(vec![], begin(ENTRY, UNIT, [1, 0, 0, 0]));
    rejects(
        vec![
            load(UNIT),
            preload(METHOD),
            begin(ENTRY, UNIT, [0, 1, 0, 0]),
        ],
        bind(4, [0, 7, 0, 0]),
    );
    rejects(
        vec![
            load(UNIT),
            preload(METHOD),
            load(UNIT),
            preload(METHOD),
            begin(ENTRY, UNIT, [1, 5, 0, 0]),
        ],
        bind(5, [0; 4]),
    );
    let mut steps = loaded(&[METHOD]);
    steps.extend([NEW, CONSTRUCT, RETURN]);
    rejects(steps, handle(0));
}

#[test]
#[ignore = "requires Lean replay"]
fn statement_binds_entry_and_inputs() {
    let completed = |script, args: StarstreamValue| {
        vec![
            begin(script, args.clone(), [0; 4]),
            enter(script, args),
            RETURN,
            FinalizeCoordinator,
            FinishTransaction,
        ]
    };
    let mut tx = empty_statement();
    check(completed(METHOD, UNIT), Some(&tx), Verdict::Incomplete);
    check(completed(ENTRY, ARG), Some(&tx), Verdict::Incomplete);
    tx.inputs.push(InputUtxo {
        storage: UNIT,
        methods: vec![METHOD],
    });
    check(completed(ENTRY, UNIT), Some(&tx), Verdict::Incomplete);
}

#[test]
#[ignore = "requires Lean replay"]
fn loading_and_export_cannot_interleave_with_execution() {
    rejects(vec![load(UNIT)], begin(ENTRY, UNIT, [0; 4]));
    let mut steps = loaded(&[METHOD]);
    steps.push(call(0, METHOD, UNIT));
    rejects(steps.clone(), load(UNIT));
    rejects(steps.clone(), GET);
    rejects(steps, preload(METHOD));
}

#[test]
#[ignore = "requires Lean replay"]
fn finalize_each_coordinator_once_after_execution() {
    rejects(vec![], FinalizeCoordinator);
    rejects(init(), FinalizeCoordinator);
    let mut steps = init();
    steps.push(RETURN);
    rejects(steps.clone(), FinishTransaction);
    steps.push(FinalizeCoordinator);
    rejects(steps, FinalizeCoordinator);
}

#[test]
#[ignore = "requires Lean replay"]
fn export_storage_and_read_abi_before_finalizing() {
    let mut steps = loaded(&[METHOD]);
    steps.push(RETURN);
    rejects(steps.clone(), FinishTransaction);
    rejects(steps.clone(), FinalizeCoordinator);
    steps.push(GET);
    rejects(steps.clone(), FinishTransaction);
    rejects(steps.clone(), FinalizeCoordinator);
    steps.push(read(METHOD));
    rejects(steps, read(METHOD));
    let mut steps = loaded(&[METHOD, OTHER]);
    steps.extend([RETURN, GET]);
    rejects(steps, read(OTHER));
}

fn payment() -> Vec<Step> {
    vec![
        load(UNIT),
        preload(METHOD),
        load_token(),
        begin(ENTRY, UNIT, [1, 2, 0, 0]),
        bind(9, [7, 8, 0, 0]),
    ]
}

fn get_token(token_type_id: u32, storage: StarstreamValue) -> Step {
    GetTokenStorage {
        token_type_id,
        storage: Out(storage),
    }
}

#[test]
#[ignore = "requires Lean replay"]
fn mint_after_input_token() {
    let mut tx = payment_statement();
    tx.output_tokens.push(OutputToken {
        token: 1,
        owner: 0,
        storage: UNIT,
    });
    let mut steps = payment();
    steps.extend([
        Mint {
            constructor: CTOR,
            arguments: UNIT,
        },
        EnterMint {
            constructor: CTOR,
            arguments: UNIT,
            token_type_id: 5,
        },
        RETURN,
        handle(9),
        Attach {
            token: ResourceHandle(9),
            destination: ResourceHandle(7),
        },
        EnterAttach {
            destination: ResourceHandle(42),
            token_type_id: 5,
        },
        RETURN,
        RECEIVE,
        RETURN,
        GET,
        read(METHOD),
        get_token(3, UNIT),
        get_token(5, UNIT),
        FinalizeCoordinator,
        FinishTransaction,
    ]);
    check(steps, Some(&tx), Verdict::Accepted);
}

#[test]
#[ignore = "requires Lean replay"]
fn attachment_checks_token_type_and_existing_owner() {
    rejects(
        vec![
            load_token(),
            begin(ENTRY, UNIT, [2, 0, 0, 0]),
            bind(2, [8, 0, 0, 0]),
            NEW,
            CONSTRUCT,
            register(METHOD),
            RETURN,
            handle(7),
            Upcast {
                source: ResourceHandle(7),
                result: Out(ResourceHandle(9)),
            },
            Attach {
                token: ResourceHandle(8),
                destination: ResourceHandle(9),
            },
        ],
        EnterAttach {
            destination: ResourceHandle(42),
            token_type_id: 4,
        },
    );
    let mut steps = payment();
    steps.push(Attach {
        token: ResourceHandle(8),
        destination: ResourceHandle(7),
    });
    check(steps, Some(&payment_statement()), Verdict::RejectedStep(5));
}

#[test]
#[ignore = "requires Lean replay"]
fn token_export_checks_type_owner_and_storage() {
    let mut tx = payment_statement();
    let mut steps = payment();
    steps.extend([RETURN, GET, read(METHOD)]);
    let mut wrong_type = steps.clone();
    wrong_type.push(get_token(4, UNIT));
    check(wrong_type, Some(&tx), Verdict::RejectedStep(steps.len()));
    let mut wrong_storage = steps.clone();
    wrong_storage.push(get_token(3, StarstreamValue([1, 0, 0, 0])));
    wrong_storage.extend(FINALIZE);
    check(wrong_storage, Some(&tx), Verdict::Incomplete);
    steps.push(get_token(3, UNIT));
    steps.extend(FINALIZE);
    check(steps.clone(), Some(&tx), Verdict::Accepted);
    tx.output_tokens[0].owner = 1;
    check(steps, Some(&tx), Verdict::Incomplete);
}

#[test]
#[ignore = "requires Lean replay"]
fn unloaded_input_token_fails_the_statement() {
    let mut tx = payment_statement();
    tx.entry.resource_ids = [1, 0, 0, 0];
    tx.output_tokens.clear();
    check(roundtrip(&[METHOD]), Some(&tx), Verdict::Incomplete);
}
