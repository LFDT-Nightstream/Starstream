use starstream_interleaving_spec::{
    MethodHash, Out, ResourceArguments, ResourceHandle, StarstreamValue, Step, Trace, events,
    interleaver::{InterleavingError, interleave_transaction},
};

const ENTRY: MethodHash = MethodHash([7; 8]);

fn traces() -> Vec<Trace> {
    let script = MethodHash([42; 8]);
    let arguments = StarstreamValue([1, 2, 3, 4]);
    let result = Out(StarstreamValue([5, 6, 7, 8]));
    vec![
        Trace::new([
            Step::EnterCall {
                resources: ResourceArguments::EMPTY,
                method: ENTRY,
                arguments: StarstreamValue::UNIT_VALUE,
            },
            Step::CallCoordinator {
                resources: ResourceArguments::EMPTY,
                script,
                arguments: arguments.clone(),
            },
            Step::ReceiveCallResult {
                resources: ResourceArguments::EMPTY,
                result: result.clone(),
            },
            Step::Return {
                resources: ResourceArguments::EMPTY,
                result: Out(StarstreamValue::UNIT_VALUE),
            },
        ]),
        // The callee enters and returns exactly like a called UTXO method.
        Trace::new([
            Step::EnterCall {
                resources: ResourceArguments::EMPTY,
                method: script,
                arguments,
            },
            Step::Return {
                resources: ResourceArguments::EMPTY,
                result,
            },
        ]),
    ]
}

#[test]
fn coordinator_events_roundtrip_and_finalization_covers_both_instances() {
    let traces = traces();
    for step in traces.iter().flat_map(|t| &t.0) {
        let kind = events::EventKind::for_step(step).unwrap();
        assert_eq!(
            kind.decode(&events::encode(step), None, None).unwrap(),
            *step
        );
    }
    let transaction = interleave_transaction(&traces).unwrap();
    assert_eq!(
        transaction.trace.0[transaction.execution.0.len()..],
        [
            Step::FinalizeCoordinator,
            Step::FinalizeCoordinator,
            Step::FinishTransaction
        ]
    );
    assert_eq!(
        transaction.execution.0,
        vec![
            Step::BeginExecution {
                resource_ids: [0; 4],
                script: ENTRY,
                arguments: StarstreamValue::UNIT_VALUE,
            },
            traces[0].0[0].clone(),
            traces[0].0[1].clone(),
            traces[1].0[0].clone(),
            traces[1].0[1].clone(),
            traces[0].0[2].clone(),
            traces[0].0[3].clone()
        ]
    );
}

// The caller's inner handler runs for an effect raised by the callee and calls
// a second script; the outer scope registering the same effect is skipped.
fn effect_traces() -> Vec<Trace> {
    let effect = MethodHash([9; 8]);
    let script = MethodHash([42; 8]);
    let helper = MethodHash([43; 8]);
    let unit = StarstreamValue::UNIT_VALUE;
    let enter = |method| Step::EnterCall {
        resources: ResourceArguments::EMPTY,
        method,
        arguments: unit.clone(),
    };
    let call = |script| Step::CallCoordinator {
        resources: ResourceArguments::EMPTY,
        script,
        arguments: unit.clone(),
    };
    let ret = || Step::Return {
        resources: ResourceArguments::EMPTY,
        result: Out(unit.clone()),
    };
    let receive = || Step::ReceiveCallResult {
        resources: ResourceArguments::EMPTY,
        result: Out(unit.clone()),
    };
    let handler = |frame_id| Step::EnterEffectHandler {
        frame_id,
        effect,
        arguments: unit.clone(),
    };
    let exit = || Step::ExitEffectHandler {
        result: Out(unit.clone()),
    };
    let root = Trace::new([
        enter(ENTRY),
        Step::PushEffectHandlerFrame { frame_id: 1 },
        Step::AddEffectHandler { effect },
        Step::PushEffectHandlerFrame { frame_id: 2 },
        Step::AddEffectHandler { effect },
        call(script),
        handler(2),
        call(helper),
        receive(),
        exit(),
        receive(),
        Step::PopEffectHandlerFrame,
        Step::PopEffectHandlerFrame,
        ret(),
    ]);
    let callee = Trace::new([
        enter(script),
        Step::RaiseEffect {
            effect,
            arguments: unit.clone(),
        },
        Step::ResumeEffect {
            result: Out(unit.clone()),
        },
        ret(),
    ]);
    vec![root, callee, Trace::new([enter(helper), ret()])]
}

#[test]
fn effects_cross_coordinator_boundaries_and_handlers_can_call_scripts() {
    let traces = effect_traces();
    let transaction = interleave_transaction(&traces).unwrap();
    let steps = &transaction.execution.0;
    // begin, 6 root steps, callee entry and raise, then the activation (root
    // steps 6..10, with the helper's whole trace nested in it).
    let mut expected = traces[0].0[6..8].to_vec();
    expected.extend(traces[2].0.iter().cloned());
    expected.extend(traces[0].0[8..10].iter().cloned());
    assert_eq!(steps[9..15], expected[..]);
    assert_eq!(
        transaction
            .trace
            .0
            .iter()
            .filter(|step| matches!(step, Step::FinalizeCoordinator))
            .count(),
        3
    );
}

#[test]
fn missing_and_unconsumed_coordinator_traces_are_rejected() {
    let mut traces = traces();
    assert!(matches!(
        interleave_transaction(&traces[..1]),
        Err(InterleavingError::MissingCoordinatorTrace { .. })
    ));
    traces[1].0.push(Step::Return {
        resources: ResourceArguments::EMPTY,
        result: Out(StarstreamValue::UNIT_VALUE),
    });
    assert!(matches!(
        interleave_transaction(&traces),
        Err(InterleavingError::UnconsumedSteps { .. })
    ));
}

// The root moves a UTXO handle to a script, which returns it under a new
// caller-local handle that the root then passes on.
fn returned_handle_traces() -> Vec<Trace> {
    let constructor = MethodHash([3; 8]);
    let script = MethodHash([42; 8]);
    let helper = MethodHash([43; 8]);
    let unit = StarstreamValue::UNIT_VALUE;
    let utxo = |handle| ResourceArguments {
        kinds: 1,
        handles: [handle, 0, 0, 0],
    };
    let root = Trace::new([
        Step::EnterCall {
            resources: ResourceArguments::EMPTY,
            method: ENTRY,
            arguments: unit.clone(),
        },
        Step::NewUtxo {
            constructor,
            arguments: unit.clone(),
        },
        Step::ReceiveNewResourceHandle {
            resource: Out(ResourceHandle(1)),
        },
        Step::CallCoordinator {
            resources: utxo(1),
            script,
            arguments: unit.clone(),
        },
        Step::ReceiveCallResult {
            resources: utxo(5),
            result: Out(unit.clone()),
        },
        Step::CallCoordinator {
            resources: utxo(5),
            script: helper,
            arguments: unit.clone(),
        },
        Step::ReceiveCallResult {
            resources: ResourceArguments::EMPTY,
            result: Out(unit.clone()),
        },
        Step::Return {
            resources: ResourceArguments::EMPTY,
            result: Out(unit.clone()),
        },
    ]);
    let constructed = Trace::new([
        Step::EnterConstructor {
            constructor,
            arguments: unit.clone(),
        },
        Step::Return {
            resources: ResourceArguments::EMPTY,
            result: Out(unit.clone()),
        },
    ]);
    let callee = Trace::new([
        Step::EnterCall {
            resources: utxo(3),
            method: script,
            arguments: unit.clone(),
        },
        Step::Return {
            resources: utxo(3),
            result: Out(unit.clone()),
        },
    ]);
    let receiver = Trace::new([
        Step::EnterCall {
            resources: utxo(2),
            method: helper,
            arguments: unit.clone(),
        },
        Step::Return {
            resources: ResourceArguments::EMPTY,
            result: Out(unit),
        },
    ]);
    vec![root, constructed, callee, receiver]
}

#[test]
fn a_script_return_moves_a_handle_to_the_caller() {
    let traces = returned_handle_traces();
    for step in traces.iter().flat_map(|t| &t.0) {
        let kind = events::EventKind::for_step(step).unwrap();
        assert_eq!(
            kind.decode(&events::encode(step), None, None).unwrap(),
            *step
        );
    }
    interleave_transaction(&traces).unwrap();

    let mut unbound = traces.clone();
    unbound[0].0[4] = Step::ReceiveCallResult {
        resources: ResourceArguments::EMPTY,
        result: Out(StarstreamValue::UNIT_VALUE),
    };
    assert_eq!(
        interleave_transaction(&unbound),
        Err(InterleavingError::InvalidCallResources)
    );

    let mut stale = traces;
    let Step::CallCoordinator { resources, .. } = &mut stale[0].0[5] else {
        unreachable!()
    };
    resources.handles[0] = 1;
    assert!(matches!(
        interleave_transaction(&stale),
        Err(InterleavingError::UnknownResource { .. })
    ));
}

#[test]
#[cfg(feature = "quint")]
#[ignore = "requires Quint; run through npm test"]
fn coordinator_call_interleavings_satisfy_quint() {
    let verifier = starstream_interleaving_spec::QuintVerifier::new().unwrap();
    for traces in [traces(), effect_traces(), returned_handle_traces()] {
        let transaction = interleave_transaction(&traces).unwrap();
        verifier.verify(&transaction.execution).unwrap();
        verifier
            .verify_transaction(&transaction.trace, &transaction.statement)
            .unwrap();
        // The statement binds the entry call.
        let mut wrong = transaction.statement.clone();
        wrong.entry.script.0[0] ^= 1;
        assert!(
            verifier
                .verify_transaction(&transaction.trace, &wrong)
                .is_err()
        );
    }
}
