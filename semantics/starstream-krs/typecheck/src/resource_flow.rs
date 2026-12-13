//! Definite consumption of directly allocated locals on a straight-line checked body.

use k::builtin::{Bool, Int, List, Map, Set, map, set, string};
use starstream_typed_ast::call::{Callee, DeclId, DeclKind, DeclarationId};
use starstream_typed_ast::utxo::{ResourceMethod, TypedUtxoPart, UtxoPart};
use starstream_typed_ast::{Body, Definition, Expr, TypedBody, TypedDefinition, TypedExpression};

#[k::function(partial, internal)]
pub fn HasDefiniteResourceReuse(
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
) -> k::Term<Bool> {
    FindResourceReuse(module, definitions, definitions)
}

#[k::function(partial)]
fn FindResourceReuse(
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    remaining: k::Term<List<TypedDefinition>>,
) -> k::Term<Bool>;

#[k::function(partial)]
fn OrRemainingDefinitions(
    reused: k::Term<Bool>,
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    rest: k::Term<List<TypedDefinition>>,
) -> k::Term<Bool>;

k::equations! {
    for OrRemainingDefinitions;
    reused_in_definition: (true, _, _, _) => true;
    check_remaining_definitions: (false, module, definitions, rest) =>
        FindResourceReuse(module, definitions, rest);
}

k::equations! {
    for FindResourceReuse;
    next_definition: (module, definitions, [head, rest @ ..]) =>
        OrRemainingDefinitions(DefinitionReusesResource(module, definitions, head), module, definitions, rest);
    done: (_, _, []) => false;
}

#[k::function(partial)]
fn DefinitionReusesResource(
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    definition: k::Term<TypedDefinition>,
) -> k::Term<Bool>;

k::equations! {
    for DefinitionReusesResource;
    script: (module, definitions, Definition::Script(_, _, _, body)) =>
        CheckResourceSequence(module, definitions, body, map::empty(), set::empty());
    helper: (module, definitions, Definition::Helper(_, _, _, body)) =>
        CheckResourceSequence(module, definitions, body, map::empty(), set::empty());
    test: (module, definitions, Definition::Test(_, body)) =>
        CheckResourceSequence(module, definitions, body, map::empty(), set::empty());
    #[k::equation(owise)]
    other_definition: (_, _, _) => false;
}

#[k::function(partial)]
fn CheckResourceSequence(
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    body: k::Term<TypedBody>,
    starts: k::Term<Map<Int, Int>>,
    consumed: k::Term<Set<Int>>,
) -> k::Term<Bool>;

k::equations! {
    for CheckResourceSequence;
    binding: (module, definitions, Body::LetResource(_, slot, resource, value, next), starts, consumed) =>
        CheckResourceBinding(module, definitions, slot, resource, value, next, starts, consumed);
    scalar: (module, definitions, Body::Let(_, _, _, _, value, next), starts, consumed) =>
        CheckResourceDiscard(module, definitions, value, next, starts, consumed);
    value_binding: (module, definitions, Body::LetValue(_, _, _, _, value, next), starts, consumed) =>
        CheckResourceDiscard(module, definitions, value, next, starts, consumed);
    discard: (module, definitions, Body::Discard(value, next), starts, consumed) =>
        CheckResourceDiscard(module, definitions, value, next, starts, consumed);
    tail: (_, _, Body::Tail(value), starts, consumed) => UsesConsumedReceiver(value, starts, consumed);
    returned: (_, _, Body::Return(value), starts, consumed) => UsesConsumedReceiver(value, starts, consumed);
    #[k::equation(owise)]
    other_body: (_, _, _, _, _) => false;
}

#[k::function(partial)]
fn CheckResourceBinding(
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    slot: k::Term<Int>,
    resource: k::Term<DeclarationId>,
    value: k::Term<TypedExpression>,
    next: k::Term<TypedBody>,
    starts: k::Term<Map<Int, Int>>,
    consumed: k::Term<Set<Int>>,
) -> k::Term<Bool>;

k::equations! {
    for CheckResourceBinding;
    // Map each immutable resource slot to its allocation site, including
    // aliases created before or after consumption. Slots are frame-local.
    #[k::requires(map::in_keys(original, starts))]
    known_alias: (module, definitions, slot, _, Expr::ResourceLocal(original, _), next, starts, consumed) =>
        CheckResourceSequence(module, definitions, next, map::update(starts, slot, map::get(starts, original)), consumed);
    #[k::requires(!map::in_keys(original, starts))]
    alias: (module, definitions, _, _, Expr::ResourceLocal(original, _), next, starts, consumed) =>
        CheckResourceSequence(module, definitions, next, starts, consumed);
    // This constructor executes no work before its first yield and takes no arguments.
    allocation: (module, definitions, slot, resource, Expr::Call(Callee::Constructor(target), [], _, _), next, starts, consumed) =>
        ContinueAfterAllocation(KnownTerminalConstructor(module, definitions, resource, target), module, definitions,
            next, slot, starts, consumed);
    #[k::equation(owise)]
    unknown_binding: (module, definitions, _, _, _, next, _, _) =>
        CheckResourceSequence(module, definitions, next, map::empty(), set::empty());
}

#[k::function(partial)]
fn CheckResourceDiscard(
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    value: k::Term<TypedExpression>,
    next: k::Term<TypedBody>,
    starts: k::Term<Map<Int, Int>>,
    consumed: k::Term<Set<Int>>,
) -> k::Term<Bool>;

#[k::function(partial)]
fn OrRemainingSequence(
    reused: k::Term<Bool>,
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    next: k::Term<TypedBody>,
) -> k::Term<Bool>;

k::equations! {
    for OrRemainingSequence;
    reused_in_discard: (true, _, _, _) => true;
    check_remaining_sequence: (false, module, definitions, next) =>
        CheckResourceSequence(module, definitions, next, map::empty(), set::empty());
}

k::equations! {
    for CheckResourceDiscard;
    integer: (module, definitions, Expr::Integer(_, _), next, starts, consumed) =>
        CheckResourceSequence(module, definitions, next, starts, consumed);
    boolean: (module, definitions, Expr::Boolean(_), next, starts, consumed) =>
        CheckResourceSequence(module, definitions, next, starts, consumed);
    local: (module, definitions, Expr::Local(_, _), next, starts, consumed) =>
        CheckResourceSequence(module, definitions, next, starts, consumed);
    call: (module, definitions, Expr::MethodCall(Expr::ResourceLocal(slot, resource), Callee::Method(target), [], _, _), next, starts, consumed) =>
        CheckResourceCall(set::contains(map::get_or_default(starts, slot, slot), consumed), map::in_keys(slot, starts),
            module, definitions, resource, target, next, slot, starts, consumed);
    // Unknown evaluations may change resource state. Start a fresh analysis at later allocations.
    #[k::equation(owise)]
    other_discard: (module, definitions, value, next, starts, consumed) =>
        OrRemainingSequence(UsesConsumedReceiver(value, starts, consumed), module, definitions, next);
}

#[k::function(partial)]
fn ContinueAfterAllocation(
    known: k::Term<Bool>,
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    next: k::Term<TypedBody>,
    slot: k::Term<Int>,
    starts: k::Term<Map<Int, Int>>,
    consumed: k::Term<Set<Int>>,
) -> k::Term<Bool>;

k::equations! {
    for ContinueAfterAllocation;
    known_allocation: (true, module, definitions, next, slot, starts, consumed) =>
        CheckResourceSequence(module, definitions, next, map::update(starts, slot, slot), consumed);
    unknown_allocation: (false, module, definitions, next, _, _, _) =>
        CheckResourceSequence(module, definitions, next, map::empty(), set::empty());
}

#[k::function(partial)]
fn CheckResourceCall(
    reused: k::Term<Bool>,
    tracked: k::Term<Bool>,
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    resource: k::Term<DeclarationId>,
    target: k::Term<DeclarationId>,
    next: k::Term<TypedBody>,
    slot: k::Term<Int>,
    starts: k::Term<Map<Int, Int>>,
    consumed: k::Term<Set<Int>>,
) -> k::Term<Bool>;

k::equations! {
    for CheckResourceCall;
    consumed_receiver: (true, _, _, _, _, _, _, _, _, _) => true;
    tracked_receiver: (false, true, module, definitions, resource, target, next, slot, starts, consumed) =>
        ContinueAfterDiscard(KnownResumeMethod(module, definitions, resource, target),
            module, definitions, next, slot, starts, consumed);
    untracked_receiver: (false, false, module, definitions, _, _, next, _, _, _) =>
        CheckResourceSequence(module, definitions, next, map::empty(), set::empty());
}

#[k::function(partial)]
fn ContinueAfterDiscard(
    known: k::Term<Bool>,
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    next: k::Term<TypedBody>,
    slot: k::Term<Int>,
    starts: k::Term<Map<Int, Int>>,
    consumed: k::Term<Set<Int>>,
) -> k::Term<Bool>;

k::equations! {
    for ContinueAfterDiscard;
    known_consumption: (true, module, definitions, next, slot, starts, consumed) =>
        CheckResourceSequence(module, definitions, next, starts,
            set::union(consumed, set::item(map::get(starts, slot))));
    unknown_discard: (false, module, definitions, next, _, _, _) =>
        CheckResourceSequence(module, definitions, next, map::empty(), set::empty());
}

#[k::function(partial)]
fn UsesConsumedReceiver(
    value: k::Term<TypedExpression>,
    starts: k::Term<Map<Int, Int>>,
    consumed: k::Term<Set<Int>>,
) -> k::Term<Bool>;

k::equations! {
    for UsesConsumedReceiver;
    direct_receiver: (Expr::MethodCall(Expr::ResourceLocal(slot, _), _, _, _, _), starts, consumed) =>
        set::contains(map::get_or_default(starts, slot, slot), consumed);
    binary: (Expr::Binary(_, _, left, right), starts, consumed) =>
        UsesConsumedReceiver(left, starts, consumed) || UsesConsumedReceiver(right, starts, consumed);
    #[k::equation(owise)]
    other_value: (_, _, _) => false;
}

#[k::function(partial)]
fn KnownTerminalConstructor(
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    resource: k::Term<DeclarationId>,
    target: k::Term<DeclarationId>,
) -> k::Term<Bool>;

k::equations! {
    for KnownTerminalConstructor;
    local_constructor: (module, definitions, DeclId::Declared(owner, DeclKind::Utxo(), name),
        DeclId::Declared(target_module, DeclKind::Constructor(), target)) =>
        HasTerminalConstructor(LocalResourceParts(string::eq(module, owner) && string::eq(module, target_module),
            name, definitions), name, target);
}

#[k::function(partial)]
fn KnownResumeMethod(
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    resource: k::Term<DeclarationId>,
    target: k::Term<DeclarationId>,
) -> k::Term<Bool>;

k::equations! {
    for KnownResumeMethod;
    local_method: (module, definitions, DeclId::Declared(owner, DeclKind::Utxo(), name),
        DeclId::Declared(target_module, DeclKind::Method(), target)) =>
        HasResumeMethod(LocalResourceParts(string::eq(module, owner) && string::eq(module, target_module),
            name, definitions), name, target);
    // An ABI method can share a spelling with a public resume method.
    // This analysis has no proof of the selected implementation's body.
    #[k::equation(owise)]
    other_method_identity: (_, _, _, _) => false;
}

#[k::function(partial)]
fn LocalResourceParts(
    local: k::Term<Bool>,
    name: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
) -> k::Term<List<TypedUtxoPart>>;

k::equations! {
    for LocalResourceParts;
    local_parts: (true, name, definitions) => ResourceParts(name, definitions);
    imported_parts: (false, _, _) => [];
}

#[k::function(partial)]
fn ResourceParts(
    name: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
) -> k::Term<List<TypedUtxoPart>>;

k::equations! {
    for ResourceParts;
    #[k::requires(string::eq(name, candidate))]
    matching_utxo: (name, [Definition::Utxo(candidate, _, parts), ..]) => parts;
    #[k::equation(owise)]
    later_utxo: (name, [_, rest @ ..]) => ResourceParts(name, rest);
    absent_utxo: (_, []) => [];
}

#[k::function(total)]
fn HasTerminalConstructor(
    parts: k::Term<List<TypedUtxoPart>>,
    resource: k::Term<string::String>,
    target: k::Term<string::String>,
) -> k::Term<Bool>;

#[k::function(total)]
fn HasResumeMethod(
    parts: k::Term<List<TypedUtxoPart>>,
    resource: k::Term<string::String>,
    target: k::Term<string::String>,
) -> k::Term<Bool>;

k::equations! {
    for HasTerminalConstructor;
    terminal_continuation: ([UtxoPart::Constructor(name, [], Body::Yield(_, Body::Return(Expr::Unit()))), rest @ ..], resource, target) =>
        string::eq(target, string::concat(resource, string::concat("::", name))) ||
        HasTerminalConstructor(rest, resource, target);
    #[k::equation(owise)]
    later_constructor: ([_, rest @ ..], resource, target) => HasTerminalConstructor(rest, resource, target);
    no_constructor: ([], _, _) => false;
}

k::equations! {
    for HasResumeMethod;
    direct_resume: ([UtxoPart::PublicMethod(ResourceMethod::Method(name, [], _, Body::Resume())), rest @ ..], resource, target) =>
        string::eq(target, string::concat(resource, string::concat("::", name))) ||
        HasResumeMethod(rest, resource, target);
    #[k::equation(owise)]
    later_method: ([_, rest @ ..], resource, target) => HasResumeMethod(rest, resource, target);
    no_method: ([], _, _) => false;
}
