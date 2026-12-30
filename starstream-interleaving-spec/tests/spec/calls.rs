use super::*;

const VALUE: StarstreamValue = StarstreamValue([42, 0, 0, 0]);
const NEW_VALUE: Step = NewUtxo {
    constructor: CTOR,
    arguments: VALUE,
};
const ENTER_VALUE: Step = EnterConstructor {
    constructor: CTOR,
    arguments: VALUE,
};

fn created() -> Vec<Step> {
    let mut steps = init();
    steps.extend([NEW_VALUE, ENTER_VALUE, register(METHOD), RETURN, handle(0)]);
    steps
}

fn invoked() -> Vec<Step> {
    let mut steps = created();
    steps.extend([call(0, METHOD, VALUE), enter(METHOD, VALUE)]);
    steps
}

#[test]
#[ignore = "requires Lean replay"]
fn entry_protocol() {
    let start = begin(ENTRY, UNIT, [0; 4]);
    rejects(vec![], RETURN);
    rejects(vec![], NEW);
    rejects(vec![], enter(ENTRY, UNIT));
    rejects(init(), start.clone());
    rejects(vec![start.clone()], enter(METHOD, UNIT));
    rejects(vec![start.clone()], NEW);
    rejects(vec![start], RETURN);

    let start = begin(ENTRY, ARG, [0; 4]);
    rejects(vec![start.clone()], enter(ENTRY, UNIT));
    accepts(vec![start, enter(ENTRY, ARG), RETURN]);
    rejects(init(), YieldBegin);
}

#[test]
#[ignore = "requires Lean replay"]
fn constructor_entry_and_execution_completion() {
    let mut steps = init();
    steps.push(NEW_VALUE);
    rejects(steps.clone(), RETURN);
    rejects(
        steps.clone(),
        EnterConstructor {
            constructor: OTHER,
            arguments: VALUE,
        },
    );
    steps.push(ENTER_VALUE);
    rejects(steps.clone(), ENTER_VALUE);
    steps.push(RETURN);
    check(steps, None, Verdict::Incomplete);

    let mut steps = created();
    steps.push(RETURN);
    accepts(steps.clone());
    rejects(
        steps,
        NewUtxo {
            constructor: CTOR,
            arguments: StarstreamValue([7, 0, 0, 0]),
        },
    );
}

#[test]
#[ignore = "requires Lean replay"]
fn constructor_handle_must_be_received_and_fresh() {
    let mut steps = init();
    steps.extend([NEW, CONSTRUCT]);
    rejects(
        steps.clone(),
        Return {
            result: Out(StarstreamValue([1, 0, 0, 0])),
        },
    );
    steps.push(RETURN);
    rejects(steps.clone(), RETURN);
    rejects(
        steps.clone(),
        RaiseEffect {
            effect: OTHER,
            arguments: UNIT,
        },
    );
    // Even a consumed instance keeps its binding.
    steps.extend([handle(0), NEW, CONSTRUCT, RETURN]);
    rejects(steps, handle(0));
}

#[test]
#[ignore = "requires Lean replay"]
fn method_entry_and_result() {
    rejects(created(), call(0, OTHER, VALUE));
    let mut steps = created();
    steps.push(call(0, METHOD, VALUE));
    rejects(steps, enter(OTHER, VALUE));
    rejects(invoked(), enter(METHOD, VALUE));

    let result = Out(StarstreamValue([7, 8, 0, 0]));
    let mut steps = invoked();
    steps.extend([
        Return {
            result: result.clone(),
        },
        ReceiveCallResult {
            result: result.clone(),
        },
        RETURN,
    ]);
    accepts(steps);
    let mut steps = invoked();
    steps.push(Return {
        result: Out(StarstreamValue([7, 9, 0, 0])),
    });
    rejects(steps, ReceiveCallResult { result });
}

#[test]
#[ignore = "requires Lean replay"]
fn cannot_skip_method_result() {
    let mut steps = constructed();
    steps.extend([call(0, METHOD, UNIT), enter(METHOD, UNIT), RETURN]);
    rejects(steps.clone(), RETURN);
    rejects(
        steps,
        RaiseEffect {
            effect: OTHER,
            arguments: UNIT,
        },
    );
}

#[test]
#[ignore = "requires Lean replay"]
fn method_abi_across_yield() {
    let mut steps = invoked();
    steps.extend([
        RETURN,
        RECEIVE,
        call(0, METHOD, VALUE),
        enter(METHOD, VALUE),
        RETURN,
        RECEIVE,
        RETURN,
    ]);
    accepts(steps);

    let mut steps = invoked();
    steps.extend([YieldBegin, register(OTHER), RETURN, RECEIVE]);
    rejects(steps, call(0, METHOD, VALUE));

    let mut steps = init();
    steps.extend([
        NEW_VALUE,
        ENTER_VALUE,
        register(METHOD),
        register(METHOD),
        RETURN,
        handle(0),
        RETURN,
    ]);
    accepts(steps);
}

#[test]
#[ignore = "requires Lean replay"]
fn registrations_are_local_to_each_utxo() {
    let mut steps = constructed();
    steps.extend([NEW, CONSTRUCT, register(OTHER), RETURN, handle(1)]);
    rejects(steps, call(1, METHOD, UNIT));

    let mut steps = constructed();
    steps.extend([
        NEW,
        CONSTRUCT,
        register(METHOD),
        RETURN,
        handle(1),
        call(0, METHOD, UNIT),
        enter(METHOD, UNIT),
        YieldBegin,
        register(OTHER),
        RETURN,
        RECEIVE,
        call(1, METHOD, UNIT),
        enter(METHOD, UNIT),
        RETURN,
        RECEIVE,
        RETURN,
    ]);
    accepts(steps);
}

// Coordinator calls. The allocation and
// handler restoration checks inspect the state directly in Tests.lean.
const A: MethodHash = MethodHash([20; 8]);
const B: MethodHash = MethodHash([21; 8]);

fn coordinator(script: MethodHash) -> Step {
    CallCoordinator {
        resources: ResourceArguments::EMPTY,
        script,
        arguments: ARG,
    }
}

fn entered() -> Vec<Step> {
    let mut steps = init();
    steps.extend([coordinator(A), enter(A, ARG)]);
    steps
}

#[test]
#[ignore = "requires Lean replay"]
fn coordinator_entry() {
    let mut steps = init();
    steps.push(coordinator(A));
    rejects(steps.clone(), enter(B, ARG));
    rejects(steps.clone(), enter(A, RESULT));
    rejects(
        steps,
        Return {
            result: Out(RESULT),
        },
    );
    let mut steps = init();
    steps.extend([NEW, CONSTRUCT]);
    rejects(steps, coordinator(A));
    let mut steps = entered();
    steps.push(PushEffectHandlerFrame { frame_id: 9 });
    rejects(
        steps,
        Return {
            result: Out(RESULT),
        },
    );
}

#[test]
#[ignore = "requires Lean replay"]
fn coordinator_receive() {
    let mut steps = entered();
    steps.push(Return {
        result: Out(RESULT),
    });
    rejects(steps.clone(), ReceiveCallResult { result: Out(ARG) });
    rejects(steps.clone(), handle(0));
    rejects(steps.clone(), coordinator(B));
    steps.push(ReceiveCallResult {
        result: Out(RESULT),
    });
    rejects(
        steps,
        ReceiveCallResult {
            result: Out(RESULT),
        },
    );
}

#[test]
#[ignore = "requires Lean replay"]
fn coordinator_finalization_count() {
    let mut steps = entered();
    let ret = Return {
        result: Out(RESULT),
    };
    let receive = ReceiveCallResult {
        result: Out(RESULT),
    };
    steps.extend([
        coordinator(A),
        enter(A, ARG),
        ret.clone(),
        receive.clone(),
        ret.clone(),
        receive.clone(),
        coordinator(A),
        enter(A, ARG),
        ret,
        receive,
        RETURN,
        FinalizeCoordinator,
    ]);
    rejects(steps.clone(), FinishTransaction);
    steps.extend([
        FinalizeCoordinator,
        FinalizeCoordinator,
        FinalizeCoordinator,
    ]);
    rejects(steps, FinalizeCoordinator);
}
