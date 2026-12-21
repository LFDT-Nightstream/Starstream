//! Handwritten spec traces, independent of the interleaver and circuit.
#![cfg(feature = "lean")]

use starstream_interleaving_spec::{
    MethodHash, Out, ResourceArguments, ResourceHandle, StarstreamValue, Step, Step::*, Trace,
    TransactionStatement, lean::Verdict,
};

mod calls;
mod effects;
mod transactions;

const ENTRY: MethodHash = MethodHash([10; 8]);
const CTOR: MethodHash = MethodHash([11; 8]);
const METHOD: MethodHash = MethodHash([1, 0, 1, 0, 1, 0, 1, 0]);
const OTHER: MethodHash = MethodHash([2, 0, 1, 0, 1, 0, 1, 0]);
const UNIT: StarstreamValue = StarstreamValue::UNIT_VALUE;
const ARG: StarstreamValue = StarstreamValue([1, 2, 3, 4]);
const RESULT: StarstreamValue = StarstreamValue([5, 6, 7, 8]);
const RETURN: Step = Return { result: Out(UNIT) };
const RECEIVE: Step = ReceiveCallResult { result: Out(UNIT) };
const NEW: Step = NewUtxo {
    constructor: CTOR,
    arguments: UNIT,
};
const CONSTRUCT: Step = EnterConstructor {
    constructor: CTOR,
    arguments: UNIT,
};

#[track_caller]
fn check(steps: Vec<Step>, statement: Option<&TransactionStatement>, expected: Verdict) {
    let trace = Trace(steps);
    let actual = starstream_interleaving_spec::lean::replay(&trace, statement).unwrap();

    assert_eq!(actual, expected, "{trace:?}");
}

#[track_caller]
fn rejects(mut steps: Vec<Step>, last: Step) {
    let index = steps.len();
    steps.push(last);
    check(steps, None, Verdict::RejectedStep(index));
}

#[track_caller]
fn accepts(steps: Vec<Step>) {
    check(steps, None, Verdict::Accepted);
}

fn begin(script: MethodHash, arguments: StarstreamValue, resource_ids: [u32; 4]) -> Step {
    BeginExecution {
        script,
        arguments,
        resource_ids,
    }
}

fn enter(method: MethodHash, arguments: StarstreamValue) -> Step {
    EnterCall {
        method,
        arguments,
        resources: ResourceArguments::EMPTY,
    }
}

fn init() -> Vec<Step> {
    vec![begin(ENTRY, UNIT, [0; 4]), enter(ENTRY, UNIT)]
}

fn handle(id: u32) -> Step {
    ReceiveNewResourceHandle {
        resource: Out(ResourceHandle(id)),
    }
}

fn call(id: u32, method: MethodHash, arguments: StarstreamValue) -> Step {
    CallMethod {
        resource: ResourceHandle(id),
        method,
        arguments,
    }
}

fn register(method: MethodHash) -> Step {
    RegisterMethod { method }
}

fn constructed() -> Vec<Step> {
    let mut steps = init();
    steps.extend([NEW, CONSTRUCT, register(METHOD), RETURN, handle(0)]);
    steps
}
