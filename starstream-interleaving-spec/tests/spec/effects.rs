use super::*;

const E: MethodHash = MethodHash([30; 8]);
const F: MethodHash = MethodHash([31; 8]);
const EXIT: Step = ExitEffectHandler { result: Out(UNIT) };
const RESUME: Step = ResumeEffect { result: Out(UNIT) };

fn push(frame_id: u32) -> Step {
    PushEffectHandlerFrame { frame_id }
}

fn add(effect: MethodHash) -> Step {
    AddEffectHandler { effect }
}

fn raise(effect: MethodHash) -> Step {
    RaiseEffect {
        effect,
        arguments: UNIT,
    }
}

fn handler(frame_id: u32, effect: MethodHash) -> Step {
    EnterEffectHandler {
        frame_id,
        effect,
        arguments: UNIT,
    }
}

fn root() -> Vec<Step> {
    let mut steps = init();
    steps.extend([push(1), add(E)]);
    steps
}

#[test]
#[ignore = "requires Lean replay"]
fn constructor_can_raise_before_registration_only() {
    let mut steps = init();
    steps.extend([
        push(1),
        add(METHOD),
        NEW,
        CONSTRUCT,
        raise(METHOD),
        handler(1, METHOD),
        EXIT,
        RESUME,
        register(METHOD),
        RETURN,
        handle(0),
        PopEffectHandlerFrame,
        RETURN,
    ]);
    accepts(steps);
    let mut steps = init();
    steps.extend([NEW, CONSTRUCT, register(METHOD)]);
    rejects(steps, raise(METHOD));
    let mut steps = constructed();
    steps.extend([call(0, METHOD, UNIT), enter(METHOD, UNIT), YieldBegin]);
    rejects(steps, raise(METHOD));
}

#[test]
#[ignore = "requires Lean replay"]
fn dispatch_matches_arguments_effect_and_result() {
    let mut steps = root();
    steps.push(raise(E));
    let wrong = StarstreamValue([1, 0, 0, 0]);
    rejects(
        steps.clone(),
        EnterEffectHandler {
            frame_id: 1,
            effect: E,
            arguments: wrong.clone(),
        },
    );
    rejects(steps.clone(), handler(1, F));
    steps.extend([handler(1, E), EXIT]);
    rejects(steps, ResumeEffect { result: Out(wrong) });
}

#[test]
#[ignore = "requires Lean replay"]
fn search_requires_a_pending_effect_and_a_matching_scope() {
    rejects(root(), SkipEffectHandler);
    let mut steps = init();
    steps.push(raise(E));
    rejects(steps, handler(1, E));
    let mut steps = root();
    steps.extend([raise(F), SkipEffectHandler]);
    rejects(steps, SkipEffectHandler);

    let mut steps = root();
    steps.push(raise(E));
    rejects(steps.clone(), SkipEffectHandler);
    rejects(steps, PopEffectHandlerFrame);
    let mut steps = root();
    steps.extend([push(2), add(E), raise(E)]);
    rejects(steps, handler(1, E));
}

#[test]
#[ignore = "requires Lean replay"]
fn handler_cannot_see_sibling_or_suspended_child() {
    let mut steps = root();
    steps.extend([add(F), raise(E), handler(1, E), raise(F)]);
    rejects(steps, handler(1, F));

    let mut steps = root();
    steps.extend([
        NEW,
        CONSTRUCT,
        push(2),
        add(F),
        raise(E),
        SkipEffectHandler,
        handler(1, E),
        raise(F),
    ]);
    rejects(steps, handler(2, F));
}

#[test]
#[ignore = "requires Lean replay"]
fn return_and_handler_exit_require_balanced_scopes() {
    let mut steps = init();
    steps.extend([NEW, CONSTRUCT, push(2)]);
    rejects(steps, RETURN);
    let mut steps = root();
    steps.extend([raise(E), handler(1, E), push(2), add(F)]);
    rejects(steps, EXIT);
}
