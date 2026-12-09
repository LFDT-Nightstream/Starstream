use crate::ccs::layout::*;
use crate::tests::CONSTRUCTOR;
use crate::{Error, Unsatisfied, build_witness_rows, verify_witness_rows};
use neo_math::F;
use p3_field::PrimeCharacteristicRing;
use starstream_interleaving_spec::{
    MethodHash, ResourceArguments, ResourceHandle, StarstreamValue, Step, Trace,
};
use std::collections::BTreeSet;

fn bindings(first_input: bool, second_input: bool, duplicate: bool) -> Trace {
    // Inputs load before the entry call; constructors run in its body.
    let (mut loading, mut steps) = (Vec::new(), Vec::new());
    for (index, input) in [first_input, second_input].into_iter().enumerate() {
        let handle = ResourceHandle(if duplicate { 0 } else { index as u32 });
        if input {
            loading.push(Step::SetStorage {
                kind: starstream_interleaving_spec::StorageKind::Utxo,
                ty: CONSTRUCTOR,
                storage: StarstreamValue::UNIT_VALUE,
                entry_handle: handle,
            });
            loading.push(Step::PreloadMethod {
                method: MethodHash([1; 8]),
            });
        } else {
            steps.extend([
                Step::NewUtxo {
                    constructor: CONSTRUCTOR,
                    arguments: StarstreamValue::UNIT_VALUE,
                },
                Step::EnterConstructor {
                    constructor: CONSTRUCTOR,
                    arguments: StarstreamValue::UNIT_VALUE,
                },
                Step::Return {
                    resources: ResourceArguments::EMPTY,
                    result: StarstreamValue::UNIT_VALUE.into(),
                },
                Step::ReceiveNewResourceHandle {
                    resource: handle.into(),
                },
            ]);
        }
    }
    steps.push(Step::Return {
        resources: ResourceArguments::EMPTY,
        result: StarstreamValue::UNIT_VALUE.into(),
    });
    crate::tests::loaded(loading, steps)
}

#[test]
fn bindings_require_empty_keys_at_both_write_sites() {
    for (first_input, second_input) in [(false, false), (true, false), (true, true)] {
        let (rows, preload) = build_witness_rows(&bindings(first_input, second_input, false));
        verify_witness_rows(&rows, &preload).unwrap();
        let (mut rows, preload) = build_witness_rows(&bindings(first_input, second_input, true));
        assert!(matches!(
            verify_witness_rows(&rows, &preload),
            Err(Error::Unsatisfied(Unsatisfied::Memory { .. }))
        ));

        // Supplying the actual old target must not bypass the freshness rule.
        let second_write = rows
            .iter_mut()
            .filter(|row| {
                row[COL_RESOURCE_RESOLVER_WRITE] == F::ONE
                    || row[COL_CALL_HANDLE_WRITE[0]] == F::ONE
            })
            .last()
            .unwrap();
        second_write[COL_UNBOUND_VALUE] = F::ONE; // Utxo(0)
        assert!(matches!(
            verify_witness_rows(&rows, &preload),
            Err(Error::Unsatisfied(Unsatisfied::Constraint {
                constraint,
                ..
            })) if constraint == "unbound memory value is zero"));
    }
}

#[test]
fn duplicate_constructor_bindings_fail_across_batch_sizes() {
    for size in [1, 2, 8] {
        crate::verify_sat_batched(&bindings(false, false, false), size, &Default::default())
            .unwrap();
        assert!(
            crate::verify_sat_batched(&bindings(false, false, true), size, &Default::default())
                .is_err()
        );
    }
}

#[test]
fn storage_loads_bind_each_kind_in_its_own_index_space() {
    use crate::CoroutineId::{Coord, Token, Utxo};
    use starstream_interleaving_spec::StorageKind;

    let load = |kind, handle| Step::SetStorage {
        kind,
        ty: CONSTRUCTOR,
        storage: StarstreamValue([1, 2, 3, 4]),
        entry_handle: ResourceHandle(handle),
    };
    let trace = crate::tests::loaded(
        [
            load(StorageKind::Utxo, 8),
            Step::PreloadMethod {
                method: MethodHash([1; 8]),
            },
            load(StorageKind::Token { interface: 2 }, 7),
            load(StorageKind::Token { interface: 2 }, 9),
        ],
        [Step::Return {
            resources: ResourceArguments::EMPTY,
            result: StarstreamValue::UNIT_VALUE.into(),
        }],
    );
    let roots = crate::commitment::tests::expected(
        &trace,
        &[Utxo(0), Token(0), Token(1), Coord(1), Coord(1)],
    );
    crate::verify_sat_with_commitments(&trace, 3, &roots, &Default::default()).unwrap();
    let (rows, preload) = build_witness_rows(&trace);
    verify_witness_rows(&rows, &preload).unwrap();
    let entry = rows
        .iter()
        .find(|row| row[COL_SEL_ENTER_CALL] == F::ONE)
        .unwrap();
    for (lane, (id, handle)) in [(Utxo(0), 8), (Token(0), 7), (Token(1), 9)]
        .into_iter()
        .enumerate()
    {
        assert_eq!(entry[COL_CALL_RESOURCE_ID[lane]], id.field());
        assert_eq!(entry[COL_CALL_HANDLE[lane]], F::new(handle));
        assert_eq!(entry[COL_CALL_HANDLE_WRITE[lane]], F::ONE);
    }

    let mut late_utxo = trace.clone();
    late_utxo.0[..3].rotate_right(1);
    assert!(crate::verify_sat(&late_utxo, &Default::default()).is_err());

    let mut late_method = trace.clone();
    late_method.0.insert(3, trace.0[1].clone());
    assert!(crate::verify_sat(&late_method, &Default::default()).is_err());

    let mut missing_abi = trace;
    missing_abi.0.remove(1);
    assert!(crate::verify_sat(&missing_abi, &Default::default()).is_err());
}

#[test]
fn attach_resolves_both_handles_and_requires_a_detached_token() {
    use crate::CoroutineId::{Token, Utxo};
    use starstream_interleaving_spec::{Out, StorageKind};
    let unit = StarstreamValue::UNIT_VALUE;
    let load = |kind, handle| Step::SetStorage {
        kind,
        ty: CONSTRUCTOR,
        entry_handle: ResourceHandle(handle),
        storage: unit.clone(),
    };
    let done = Step::Return {
        resources: ResourceArguments::EMPTY,
        result: Out(unit.clone()),
    };
    let attach = Step::Attach {
        token: ResourceHandle(8),
        destination: ResourceHandle(7),
    };
    let enter = Step::EnterAttach {
        interface: 3,
        destination: ResourceHandle(42),
    };
    let receive = Step::ReceiveCallResult {
        resources: ResourceArguments::EMPTY,
        result: Out(unit.clone()),
    };
    let upcast = Step::Upcast {
        source: ResourceHandle(7),
        result: Out(ResourceHandle(7)),
    };
    let trace = crate::tests::loaded(
        [
            load(StorageKind::Utxo, 7),
            Step::PreloadMethod {
                method: MethodHash([1; 8]),
            },
            load(StorageKind::Token { interface: 3 }, 8),
        ],
        [
            upcast.clone(),
            attach.clone(),
            enter.clone(),
            done.clone(),
            receive.clone(),
            done.clone(),
        ],
    );
    crate::verify_sat(&trace, &Default::default()).unwrap();
    let (rows, preload) = build_witness_rows(&trace);
    let index = |step: &Step| trace.0.iter().position(|s| s == step).unwrap();
    let call = index(&attach);
    // The execution fixture starts detached. With the same trace and a ledger
    // input, the attach write must see the packed owner rather than zero.
    let (_, mut statement) = crate::transaction::tests::fixture();
    statement.inputs[0].storage = unit.clone();
    statement.outputs[0].storage = unit.clone();
    statement
        .input_tokens
        .push(starstream_interleaving_spec::InputToken {
            owner: 0,
            storage: unit.clone(),
        });
    statement
        .output_tokens
        .push(starstream_interleaving_spec::OutputToken {
            token: 0,
            owner: 0,
            storage: unit.clone(),
        });
    assert!(matches!(
        crate::verify_transaction_sat(&trace, 1, &statement, &Default::default()),
        Err(Error::Unsatisfied(Unsatisfied::Memory(neo_application::MemoryCheckError::ReadModifyWriteMismatch {
            memory: crate::memory::MemoryId::TokenOwner, address, row, expected, actual: 0,
        }))) if row == call && address == [Token(0).encoded()] && expected == Utxo(0).encoded()
    ));
    let entry = index(&enter);
    assert_eq!(rows[call][COL_CALL_TARGET], Token(0).field());
    assert_eq!(rows[call][COL_RESOLVER_SECOND_VALUE], Utxo(0).field());
    assert_eq!(
        rows[entry][COL_RESOURCE_RESOLVER_ADDR_CID],
        Token(0).field()
    );
    assert_eq!(rows[entry][COL_RESOURCE_RESOLVER_ADDR_HANDLE], F::new(42));
    assert_eq!(rows[entry][COL_RESOURCE_RESOLVER_VALUE], Utxo(0).field());

    for (row, column, value) in [
        (call, COL_RESOLVER_SECOND_VALUE, Utxo(1).field()),
        (entry, COL_RESOURCE_RESOLVER_VALUE, Utxo(1).field()),
    ] {
        let mut changed = rows.clone();
        changed[row][column] = value;
        assert!(verify_witness_rows(&changed, &preload).is_err());
    }
    for (position, replacement) in [
        (
            index(&upcast),
            Step::Upcast {
                source: ResourceHandle(99),
                result: Out(ResourceHandle(99)),
            },
        ),
        (
            index(&upcast),
            Step::Upcast {
                source: ResourceHandle(7),
                result: Out(ResourceHandle(9)),
            },
        ),
        (
            call,
            Step::Attach {
                token: ResourceHandle(7),
                destination: ResourceHandle(7),
            },
        ),
        (
            call,
            Step::Attach {
                token: ResourceHandle(8),
                destination: ResourceHandle(8),
            },
        ),
        (
            entry,
            Step::EnterAttach {
                interface: 4,
                destination: ResourceHandle(42),
            },
        ),
    ] {
        let mut changed = trace.clone();
        changed.0[position] = replacement;
        assert!(crate::verify_sat(&changed, &Default::default()).is_err());
    }

    let mut non_unit = trace.clone();
    let result = Out(StarstreamValue([1, 0, 0, 0]));
    non_unit.0[entry + 1] = Step::Return {
        resources: ResourceArguments::EMPTY,
        result: result.clone(),
    };
    non_unit.0[entry + 2] = Step::ReceiveCallResult {
        resources: ResourceArguments::EMPTY,
        result,
    };
    assert!(crate::verify_sat(&non_unit, &Default::default()).is_err());

    let mut returned = trace.clone();
    let utxo = |handle| ResourceArguments {
        kinds: 1,
        handles: [handle, 0, 0, 0],
    };
    returned.0[entry + 1] = Step::Return {
        resources: utxo(42),
        result: Out(unit.clone()),
    };
    returned.0[entry + 2] = Step::ReceiveCallResult {
        resources: utxo(9),
        result: Out(unit.clone()),
    };
    assert!(crate::verify_sat(&returned, &Default::default()).is_err());

    // Use a fresh callback handle so only the token's existing ownership conflicts.
    let mut twice = trace;
    let last = twice.0.len() - 1;
    twice.0.splice(
        last..last,
        [
            attach,
            Step::EnterAttach {
                interface: 3,
                destination: ResourceHandle(43),
            },
            done,
            receive,
        ],
    );
    assert!(crate::verify_sat(&twice, &Default::default()).is_err());
}

fn check_token_output(trace: &Trace, owner: u32) -> Result<(), Error> {
    use starstream_interleaving_spec::OutputToken;
    let output = OutputToken {
        token: 0,
        owner,
        storage: StarstreamValue::UNIT_VALUE,
    };
    let normalized = crate::step::normalize_with_inputs(trace, &Default::default(), &[output]);
    let preload = crate::memory::preload_tables(&normalized.method_table);
    let rows = normalized
        .steps
        .iter()
        .map(crate::witness::build_witness_vector)
        .collect::<Vec<_>>();
    verify_witness_rows(&rows, &preload)
}

#[test]
fn token_finalization_reads_the_owner_written_by_attach() {
    use crate::CoroutineId::{Token, Utxo};
    use starstream_interleaving_spec::StorageKind;
    let unit = StarstreamValue::UNIT_VALUE;
    let method = MethodHash([1; 8]);
    let done = Step::Return {
        resources: ResourceArguments::EMPTY,
        result: unit.clone().into(),
    };
    let trace = crate::tests::loaded(
        [
            Step::SetStorage {
                kind: StorageKind::Utxo,
                ty: CONSTRUCTOR,
                entry_handle: ResourceHandle(7),
                storage: unit.clone(),
            },
            Step::PreloadMethod { method },
            Step::SetStorage {
                kind: StorageKind::Token { interface: 3 },
                ty: CONSTRUCTOR,
                entry_handle: ResourceHandle(8),
                storage: unit.clone(),
            },
        ],
        [
            Step::Attach {
                token: ResourceHandle(8),
                destination: ResourceHandle(7),
            },
            Step::EnterAttach {
                interface: 3,
                destination: ResourceHandle(42),
            },
            done.clone(),
            Step::ReceiveCallResult {
                resources: ResourceArguments::EMPTY,
                result: unit.clone().into(),
            },
            done,
            Step::GetStorage {
                storage: unit.clone().into(),
            },
            Step::ReadAbi { method },
            Step::GetTokenStorage {
                interface: 3,
                storage: unit.clone().into(),
            },
            Step::FinalizeCoordinator,
            Step::FinishTransaction,
        ],
    );
    let getter = trace
        .0
        .iter()
        .position(|step| matches!(step, Step::GetTokenStorage { .. }))
        .unwrap();
    // Execution-only preload leaves the token detached. Only Attach can supply the owner.
    check_token_output(&trace, 0).unwrap();
    assert!(matches!(check_token_output(&trace, 1),
        Err(Error::Unsatisfied(Unsatisfied::Memory(neo_application::MemoryCheckError::ReadMismatch {
            memory: crate::memory::MemoryId::TokenOwner, address, row, expected, actual,
        }))) if row == getter && address == [Token(0).encoded()] && expected == Utxo(0).encoded() && actual == Utxo(1).encoded()
    ));
}

#[test]
fn mint_requires_token_entry_matching_attach_interface_and_a_final_owner() {
    use crate::CoroutineId::{Token, Utxo};
    use crate::memory::MemoryId;
    use neo_application::MemoryCheckError::{ReadMismatch, ZeroReadMismatch};
    let unit = StarstreamValue::UNIT_VALUE;
    let done = Step::Return {
        resources: ResourceArguments::EMPTY,
        result: unit.clone().into(),
    };
    let mint_entry = Step::EnterMint {
        constructor: CONSTRUCTOR,
        arguments: unit.clone(),
        interface: 3,
    };
    let attach = Step::Attach {
        token: ResourceHandle(1),
        destination: ResourceHandle(0),
    };
    let enter_attach = Step::EnterAttach {
        interface: 3,
        destination: ResourceHandle(7),
    };
    let getter = Step::GetTokenStorage {
        interface: 3,
        storage: unit.clone().into(),
    };
    let (mut trace, _) = crate::transaction::tests::fixture();
    let position = |trace: &Trace, step: &Step| trace.0.iter().position(|s| s == step).unwrap();
    // Mint and attach before the coordinator returns to the transaction output scan.
    let body = position(&trace, &done);
    trace.0.splice(
        body..body,
        [
            Step::Mint {
                constructor: CONSTRUCTOR,
                arguments: unit.clone(),
            },
            mint_entry.clone(),
            done.clone(),
            Step::ReceiveNewResourceHandle {
                resource: ResourceHandle(1).into(),
            },
            attach.clone(),
            enter_attach.clone(),
            done,
            Step::ReceiveCallResult {
                resources: ResourceArguments::EMPTY,
                result: unit.clone().into(),
            },
        ],
    );
    let scan = position(&trace, &Step::FinalizeCoordinator);
    trace.0.insert(scan, getter.clone());
    check_token_output(&trace, 0).unwrap();

    let entry = position(&trace, &mint_entry);
    let mut wrong_kind = trace.clone();
    wrong_kind.0[entry] = Step::EnterConstructor {
        constructor: CONSTRUCTOR,
        arguments: unit.clone(),
    };
    let error = check_token_output(&wrong_kind, 0).unwrap_err();
    assert!(
        matches!(error, Error::Unsatisfied(Unsatisfied::Constraint { step, .. }) if step == entry),
        "{error}"
    );

    let mut wrong_interface = trace.clone();
    let Step::EnterMint { interface, .. } = &mut wrong_interface.0[entry] else {
        unreachable!()
    };
    *interface = 4;
    let error = check_token_output(&wrong_interface, 0).unwrap_err();
    let Error::Unsatisfied(Unsatisfied::Memory(ReadMismatch {
        memory: MemoryId::TokenInterface,
        address,
        row,
        expected,
        actual,
    })) = error
    else {
        panic!("{error}")
    };
    assert_eq!(row, position(&trace, &enter_attach));
    assert_eq!(address, [Token(0).encoded()]);
    assert_eq!((expected, actual), (4, 3));

    let start = position(&trace, &attach);
    let end = position(
        &trace,
        &Step::ReceiveCallResult {
            resources: ResourceArguments::EMPTY,
            result: unit.into(),
        },
    );
    trace.0.drain(start..=end);
    let error = check_token_output(&trace, 0).unwrap_err();
    let Error::Unsatisfied(Unsatisfied::Memory(ZeroReadMismatch {
        memory: MemoryId::TokenOwner,
        address,
        row,
        actual,
    })) = error
    else {
        panic!("{error}")
    };
    assert_eq!(row, position(&trace, &getter));
    assert_eq!(address, [Token(0).encoded()]);
    assert_eq!(actual, Utxo(0).encoded());
}

#[test]
fn coordinator_passes_four_handles_in_wit_order() {
    use crate::CoroutineId::{Token, Utxo};
    use starstream_interleaving_spec::StorageKind;

    let kinds = 0b10_01_10_01;
    let args = |handles| ResourceArguments { kinds, handles };
    let load = |kind, handle| Step::SetStorage {
        kind,
        ty: CONSTRUCTOR,
        storage: StarstreamValue::UNIT_VALUE,
        entry_handle: ResourceHandle(handle),
    };
    let method = MethodHash([1; 8]);
    let returned = Step::Return {
        resources: ResourceArguments::EMPTY,
        result: StarstreamValue::UNIT_VALUE.into(),
    };
    let trace = crate::tests::loaded(
        [
            load(StorageKind::Utxo, 0),
            Step::PreloadMethod { method },
            load(StorageKind::Utxo, 9),
            Step::PreloadMethod { method },
            load(StorageKind::Token { interface: 1 }, 7),
            load(StorageKind::Token { interface: 1 }, 8),
        ],
        [
            Step::CallCoordinator {
                script: method,
                arguments: StarstreamValue::UNIT_VALUE,
                resources: args([0, 8, 9, 7]),
            },
            Step::EnterCall {
                method,
                arguments: StarstreamValue::UNIT_VALUE,
                resources: args([0, 1, 2, 3]),
            },
            returned.clone(),
            Step::ReceiveCallResult {
                resources: ResourceArguments::EMPTY,
                result: StarstreamValue::UNIT_VALUE.into(),
            },
            returned,
        ],
    );
    let (rows, preload) = build_witness_rows(&trace);
    verify_witness_rows(&rows, &preload).unwrap();
    let entry = rows
        .iter()
        .rposition(|row| row[COL_CALL_HANDLE_WRITE[3]] == F::ONE)
        .unwrap();
    let ids = [Utxo(0), Token(1), Utxo(1), Token(0)];
    assert_eq!(
        COL_CALL_RESOURCE_ID.map(|c| rows[entry][c]),
        ids.map(|id| id.field())
    );
    let mut forged = rows.clone();
    // Substitute another live token without changing either guest's argument event.
    forged[entry][COL_CALL_RESOURCE_ID[1]] = Token(0).field();
    crate::ccs::layout::range_check_layout()
        .assign_bits(&mut forged[entry])
        .unwrap();
    assert!(verify_witness_rows(&forged, &preload).is_err());

    let mut repeated = trace.clone();
    let Step::CallCoordinator { resources, .. } = &mut repeated.0[entry - 1] else {
        unreachable!()
    };
    *resources = args([0, 8, 0, 7]);
    assert!(crate::verify_sat(&repeated, &BTreeSet::default()).is_err());

    for invalid in [
        args([0, 1, 2, 1]),
        ResourceArguments {
            kinds: 0b10_01_01_01,
            handles: [0, 1, 2, 3],
        },
    ] {
        let mut wrong = trace.clone();
        let Step::EnterCall { resources, .. } = &mut wrong.0[entry] else {
            unreachable!()
        };
        *resources = invalid;
        assert!(crate::verify_sat(&wrong, &Default::default()).is_err());
    }
}

#[test]
fn type_steps_check_the_declared_type() {
    use starstream_interleaving_spec::{Out, StorageKind};
    const OTHER: MethodHash = MethodHash([0xd; 8]);
    let unit = StarstreamValue::UNIT_VALUE;
    let has_type = |resource, ty, present| Step::HasType {
        resource: ResourceHandle(resource),
        ty,
        present: Out(present),
    };
    let downcast = |source, ty, result| Step::Downcast {
        source: ResourceHandle(source),
        ty,
        result: Out(ResourceHandle(result)),
    };
    let trace = crate::tests::loaded(
        [
            Step::SetStorage {
                kind: StorageKind::Utxo,
                ty: CONSTRUCTOR,
                storage: unit.clone(),
                entry_handle: ResourceHandle(7),
            },
            Step::PreloadMethod {
                method: MethodHash([1; 8]),
            },
            Step::SetStorage {
                kind: StorageKind::Token { interface: 3 },
                ty: OTHER,
                storage: unit.clone(),
                entry_handle: ResourceHandle(8),
            },
        ],
        [
            has_type(7, CONSTRUCTOR, true),
            has_type(7, OTHER, false),
            has_type(8, OTHER, true),
            Step::NewUtxo {
                constructor: CONSTRUCTOR,
                arguments: unit.clone(),
            },
            Step::EnterConstructor {
                constructor: CONSTRUCTOR,
                arguments: unit.clone(),
            },
            Step::DeclareType { ty: OTHER },
            Step::Return {
                resources: ResourceArguments::EMPTY,
                result: Out(unit.clone()),
            },
            Step::ReceiveNewResourceHandle {
                resource: Out(ResourceHandle(9)),
            },
            has_type(9, OTHER, true),
            downcast(9, OTHER, 9),
            downcast(7, CONSTRUCTOR, 7),
            Step::Return {
                resources: ResourceArguments::EMPTY,
                result: Out(unit.clone()),
            },
        ],
    );
    crate::verify_sat(&trace, &Default::default()).unwrap();
    let index = |step: &Step| trace.0.iter().position(|s| s == step).unwrap();
    let declare = index(&Step::DeclareType { ty: OTHER });
    for (position, replacement) in [
        (
            index(&has_type(7, CONSTRUCTOR, true)),
            has_type(7, CONSTRUCTOR, false),
        ),
        (index(&has_type(7, OTHER, false)), has_type(7, OTHER, true)),
        (
            index(&has_type(8, OTHER, true)),
            has_type(8, CONSTRUCTOR, true),
        ),
        (index(&downcast(9, OTHER, 9)), downcast(9, CONSTRUCTOR, 9)),
        (
            index(&downcast(7, CONSTRUCTOR, 7)),
            downcast(7, CONSTRUCTOR, 9),
        ),
        (
            index(&downcast(7, CONSTRUCTOR, 7)),
            downcast(99, CONSTRUCTOR, 99),
        ),
        (declare, Step::DeclareType { ty: CONSTRUCTOR }),
    ] {
        let mut changed = trace.clone();
        changed.0[position] = replacement;
        assert!(crate::verify_sat(&changed, &Default::default()).is_err());
    }
    let mut twice = trace.clone();
    twice.0.insert(declare, Step::DeclareType { ty: OTHER });
    assert!(crate::verify_sat(&twice, &Default::default()).is_err());
    let first = index(&has_type(7, CONSTRUCTOR, true));
    let mut outside_constructor = trace;
    outside_constructor
        .0
        .insert(first, Step::DeclareType { ty: OTHER });
    assert!(crate::verify_sat(&outside_constructor, &Default::default()).is_err());
}

#[test]
fn script_returns_a_handle_to_its_caller() {
    use starstream_interleaving_spec::StorageKind;

    let method = MethodHash([1; 8]);
    let unit = StarstreamValue::UNIT_VALUE;
    let tokens = |kinds, handles| ResourceArguments { kinds, handles };
    let token = |handle| tokens(0b10, [handle, 0, 0, 0]);
    let load = |handle| Step::SetStorage {
        kind: StorageKind::Token { interface: 1 },
        ty: CONSTRUCTOR,
        storage: unit.clone(),
        entry_handle: ResourceHandle(handle),
    };
    let call = |resources| Step::CallCoordinator {
        resources,
        script: method,
        arguments: unit.clone(),
    };
    let enter = |resources| Step::EnterCall {
        resources,
        method,
        arguments: unit.clone(),
    };
    let ret = |resources| Step::Return {
        resources,
        result: unit.clone().into(),
    };
    let receive = |resources| Step::ReceiveCallResult {
        resources,
        result: unit.clone().into(),
    };
    let trace = crate::tests::loaded(
        [load(7), load(8)],
        [
            call(tokens(0b10_10, [7, 8, 0, 0])),
            enter(tokens(0b10_10, [3, 4, 0, 0])),
            ret(token(3)),
            receive(token(5)),
            call(token(5)),
            enter(token(2)),
            ret(ResourceArguments::EMPTY),
            receive(ResourceArguments::EMPTY),
            ret(ResourceArguments::EMPTY),
        ],
    );
    crate::verify_sat(&trace, &BTreeSet::default()).unwrap();

    let mut entry_returns = trace.clone();
    entry_returns.0.truncate(8);
    entry_returns.0.push(ret(token(5)));
    crate::verify_sat(&entry_returns, &BTreeSet::default()).unwrap();

    let mut dropped = trace.clone();
    dropped.0.truncate(7);
    dropped.0.push(receive(ResourceArguments::EMPTY));
    dropped.0.push(ret(ResourceArguments::EMPTY));
    let mut stale = trace.clone();
    stale.0[8] = call(token(7));
    let mut two = trace;
    two.0[6] = ret(tokens(0b10_10, [3, 4, 0, 0]));
    two.0[7] = receive(tokens(0b10_10, [5, 6, 0, 0]));
    for invalid in [dropped, stale, two] {
        assert!(crate::verify_sat(&invalid, &BTreeSet::default()).is_err());
    }
}
