//! Token identity, loading, and ownership transitions.

pub(crate) mod body;

use super::observation::{Event, InstanceEvent};
use super::snapshot::ValidStorage;
use super::utxo::{Instance, KnownLiveResource};
use super::{Activation, Destination, Receiver, Step, Target};
use crate::guest::Guest;
use crate::image::{
    Application, Arguments, EvaluatedValue, HasDeclaration, LinkedDeclaration, LinkedEntry,
    LookupDeclaration, Program, RuntimeValue, ValueData,
};
use k::builtin::{Bool, Int, List, Map, bool, kequal, list, map, string};
use starstream_typed_ast::call::{Callee, DeclarationId};
use starstream_typed_ast::token::{TokenAction, TokenOperation};

k::sorts! {
    LoadedToken;
    TokenState;
    TokenOwner;
    TokenCallbacks;
    TokenCallback;
    TokenTransition;
    TokenStep: k::KItem;
}

#[k::constructors(sort = LoadedToken, result = k::KResult)]
pub enum Input {
    #[k::syntax("loadedToken({id}, {interface}, {storage}, {owner}, {callbacks})")]
    Token {
        id: Int,
        interface: Int,
        storage: RuntimeValue,
        owner: TokenOwner,
        callbacks: TokenCallbacks,
    },
    #[k::syntax("loadedDeclaredToken({id}, {declaration}, {storage}, {owner})")]
    Declared {
        id: Int,
        declaration: DeclarationId,
        storage: Map<string::String, RuntimeValue>,
        owner: TokenOwner,
    },
}

#[k::constructors(sort = TokenState, result = k::KResult, internal)]
pub enum State {
    #[k::syntax("#guestToken({index}, {interface}, {storage}, {owner}, {callbacks})")]
    Token {
        index: Int,
        interface: Int,
        storage: RuntimeValue,
        owner: TokenOwner,
        callbacks: TokenCallbacks,
    },
    #[k::syntax("#declaredTokenState({index}, {declaration}, {storage}, {owner})")]
    Declared {
        index: Int,
        declaration: DeclarationId,
        storage: Map<string::String, RuntimeValue>,
        owner: TokenOwner,
    },
    #[k::syntax("#burningTokenState({index}, {declaration}, {storage})")]
    Burning {
        index: Int,
        declaration: DeclarationId,
        storage: Map<string::String, RuntimeValue>,
    },
    /// Keep the consumed identity reserved even though the handle is unavailable.
    #[k::syntax("#burnedTokenState({index}, {declaration})")]
    Burned {
        index: Int,
        declaration: DeclarationId,
    },
}

#[k::constructors(sort = TokenOwner, result = k::KResult)]
pub enum Owner {
    #[k::syntax("detachedToken")]
    Detached(),
    #[k::syntax("attachedTo({utxo})")]
    Attached { utxo: Int },
}

#[k::constructors(sort = TokenCallbacks, result = k::KResult)]
pub enum Callbacks {
    #[k::syntax("tokenCallbacks({attach}, {detach})")]
    Callbacks {
        attach: TokenCallback,
        detach: TokenCallback,
    },
}

#[k::constructors(sort = TokenCallback, result = k::KResult)]
pub enum Callback {
    /// The embedding has established that this callback completes without effects.
    #[k::syntax("noopTokenCallback")]
    Noop(),
    #[k::syntax("unmodeledTokenCallback")]
    Unmodeled(),
}

#[k::constructors(sort = TokenTransition, result = k::KResult, internal)]
pub enum Transition {
    #[k::syntax("#commitTokenTransfer({id}, {token}, {event})")]
    Commit {
        id: Int,
        token: TokenState,
        event: InstanceEvent,
    },
    #[k::syntax(
        "#invokeTokenCallback({id}, {index}, {declaration}, {action}, {utxo}, {resource}, {owner})"
    )]
    Callback {
        id: Int,
        index: Int,
        declaration: DeclarationId,
        action: TokenOperation,
        utxo: Int,
        resource: DeclarationId,
        owner: TokenOwner,
    },
    #[k::syntax("#invalidTokenTransfer({reason})")]
    Invalid { reason: string::String },
}

#[k::constructors(sort = TokenStep, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#applyTokenTransfer({caller}, {transition}, {destination}, {activation})")]
    Transfer {
        caller: Receiver,
        transition: TokenTransition,
        destination: Destination,
        activation: Activation,
    },
    #[k::syntax("#startHostTokenBurn({id}, {target}, {arguments})")]
    BurnFromHost {
        id: Int,
        target: DeclarationId,
        arguments: List<RuntimeValue>,
    },
}

#[k::function(partial, internal)]
pub fn ValidTokenInput(
    id: k::Term<Int>,
    interface: k::Term<Int>,
    owner: k::Term<TokenOwner>,
    tokens: k::Term<Map<Int, TokenState>>,
    instances: k::Term<Map<Int, Instance>>,
) -> k::Term<Bool> {
    if interface >= 0 && interface <= 4294967295 {
        ValidLoadedTokenHandle(id, owner, tokens, instances)
    } else {
        false
    }
}

#[k::function(partial, internal)]
pub fn ValidDeclaredTokenInput(
    image: k::Term<Program>,
    id: k::Term<Int>,
    declaration: k::Term<DeclarationId>,
    storage: k::Term<Map<string::String, RuntimeValue>>,
    owner: k::Term<TokenOwner>,
    tokens: k::Term<Map<Int, TokenState>>,
    instances: k::Term<Map<Int, Instance>>,
) -> k::Term<Bool> {
    if ValidLoadedTokenHandle(id, owner, tokens, instances) && HasDeclaration(image, declaration) {
        TokenStorageMatches(LookupDeclaration(image, declaration), storage)
    } else {
        false
    }
}

#[k::function(partial, internal)]
pub fn ValidLoadedTokenHandle(
    id: k::Term<Int>,
    owner: k::Term<TokenOwner>,
    tokens: k::Term<Map<Int, TokenState>>,
    instances: k::Term<Map<Int, Instance>>,
) -> k::Term<Bool> {
    if id >= 0 && !map::in_keys(id, tokens) {
        ValidOwner(owner, instances)
    } else {
        false
    }
}

#[k::function(partial, internal)]
pub fn TokenStorageMatches(
    entry: k::Term<LinkedDeclaration>,
    storage: k::Term<Map<string::String, RuntimeValue>>,
) -> k::Term<Bool>;

k::equations! {
    for TokenStorageMatches;
    declared_token_layout: (LinkedEntry::Token(fields, _), storage) => ValidStorage(storage, fields);
    #[k::equation(owise)]
    no_token_layout: (_, _) => false;
}

#[k::function(partial, internal)]
pub fn ValidOwner(
    owner: k::Term<TokenOwner>,
    instances: k::Term<Map<Int, Instance>>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn KnownDeclaredToken(
    tokens: k::Term<Map<Int, TokenState>>,
    id: k::Term<Int>,
    expected: k::Term<DeclarationId>,
) -> k::Term<Bool> {
    if map::in_keys(id, tokens) {
        IsDeclaredToken(map::get(tokens, id), expected)
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn IsDeclaredToken(
    state: k::Term<TokenState>,
    expected: k::Term<DeclarationId>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn KnownLiveToken(tokens: k::Term<Map<Int, TokenState>>, id: k::Term<Int>) -> k::Term<Bool> {
    if map::in_keys(id, tokens) {
        IsLiveToken(map::get(tokens, id))
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn IsLiveToken(state: k::Term<TokenState>) -> k::Term<Bool>;

k::equations! {
    for IsDeclaredToken;
    declared_token_matches: (State::Declared(_, declaration, _, _), expected) => kequal::eq(declaration, expected);
    #[k::equation(owise)]
    unavailable_typed_token: (_, _) => false;
}

k::equations! {
    for IsLiveToken;
    live_imported_token: (State::Token(_, _, _, _, _)) => true;
    live_declared_token: (State::Declared(_, _, _, _)) => true;
    #[k::equation(owise)]
    unavailable_token: (_) => false;
}

k::equations! {
    for ValidOwner;
    detached_input: (Owner::Detached(), _) => true;
    attached_input: (Owner::Attached(owner), instances) => map::in_keys(owner, instances);
}

#[k::function(total, internal)]
pub fn TransferActor(caller: k::Term<Receiver>) -> k::Term<Bool>;

k::equations! {
    for TransferActor;
    script_actor: (Target::Script(_)) => true;
    coordinator_actor: (Target::Coordinator(_, _)) => true;
    resource_actor: (Target::Utxo(_)) => false;
    token_actor: (Target::Token(_)) => false;
}

#[k::function(partial, internal)]
pub fn PlanTransfer(
    caller: k::Term<Receiver>,
    action: k::Term<TokenOperation>,
    values: k::Term<List<RuntimeValue>>,
    tokens: k::Term<Map<Int, TokenState>>,
    instances: k::Term<Map<Int, Instance>>,
) -> k::Term<TokenTransition>;

#[k::function(partial, internal)]
pub fn CheckTransfer(
    caller: k::Term<Receiver>,
    action: k::Term<TokenOperation>,
    id: k::Term<Int>,
    utxo: k::Term<Int>,
    resource: k::Term<DeclarationId>,
    token: k::Term<TokenState>,
) -> k::Term<TokenTransition>;

k::equations! {
    for PlanTransfer;
    #[k::requires(bool::and(TransferActor(caller) && KnownLiveToken(tokens, id), KnownLiveResource(instances, utxo, resource)))]
    from_known_handles: (caller, action, [ValueData::TokenHandle(id), ValueData::Handle(utxo, resource)], tokens, instances) =>
        CheckTransfer(caller, action, id, utxo, resource, map::get(tokens, id));
    #[k::equation(owise)]
    bad_token_transfer_arguments: (_, _, _, _, _) => Transition::Invalid("invalid-token-transfer-arguments");
}

k::equations! {
    for CheckTransfer;
    attach_detached: (caller, TokenAction::Attach(), id, utxo, _,
            State::Token(index, interface, storage, Owner::Detached(), Callbacks::Callbacks(Callback::Noop(), detach))) =>
        Transition::Commit(id, State::Token(index, interface, storage, Owner::Attached(utxo), Callbacks::Callbacks(Callback::Noop(), detach)),
            Event::TokenAttached(caller, id, index, utxo));
    unknown_attach_callback: (_, TokenAction::Attach(), _, _, _,
            State::Token(_, _, _, Owner::Detached(), Callbacks::Callbacks(Callback::Unmodeled(), _))) =>
        Transition::Invalid("token-attach-callback-unavailable");
    already_attached: (_, TokenAction::Attach(), _, _, _, State::Token(_, _, _, Owner::Attached(_), _)) =>
        Transition::Invalid("token-already-attached");
    attach_declared: (_, TokenAction::Attach(), id, utxo, resource, State::Declared(index, declaration, _, Owner::Detached())) =>
        Transition::Callback(id, index, declaration, TokenAction::Attach(), utxo, resource, Owner::Attached(utxo));
    already_attached_declared: (_, TokenAction::Attach(), _, _, _, State::Declared(_, _, _, Owner::Attached(_))) =>
        Transition::Invalid("token-already-attached");
    detach_owned: (caller, TokenAction::Detach(), id, utxo, _,
            State::Token(index, interface, storage, Owner::Attached(utxo), Callbacks::Callbacks(attach, Callback::Noop()))) =>
        Transition::Commit(id, State::Token(index, interface, storage, Owner::Detached(), Callbacks::Callbacks(attach, Callback::Noop())),
            Event::TokenDetached(caller, id, index, utxo));
    unknown_detach_callback: (_, TokenAction::Detach(), _, utxo, _,
            State::Token(_, _, _, Owner::Attached(utxo), Callbacks::Callbacks(_, Callback::Unmodeled()))) =>
        Transition::Invalid("token-detach-callback-unavailable");
    detach_declared: (_, TokenAction::Detach(), id, utxo, resource, State::Declared(index, declaration, _, Owner::Attached(utxo))) =>
        Transition::Callback(id, index, declaration, TokenAction::Detach(), utxo, resource, Owner::Detached());
    #[k::equation(owise)]
    detach_owner_mismatch: (_, TokenAction::Detach(), _, _, _, _) => Transition::Invalid("token-owner-mismatch");
}

k::rules! {
    for Guest;

    prepare_token_transfer: {
        k: [Step::Apply(caller, Application::Call(Callee::TokenOperation(action), _), Arguments::End(), values,
            destination, activation), ..], tokens, instances,
    } => {
        k: [Control::Transfer(caller, PlanTransfer(caller, action, values, tokens, instances), destination, activation), ..],
    };
    commit_token_transfer: {
        k: [Control::Transfer(caller, Transition::Commit(id, token, event), destination, activation), ..], tokens, instance_events,
    } => {
        k: [Step::Evaluate(caller, EvaluatedValue::Value(ValueData::Unit()), destination, activation), ..],
        tokens: map::update(tokens, id, token),
        instance_events: list::concat(instance_events, list::item(event)),
    };
    invalid_token_transfer: {
        k: [Control::Transfer(caller, Transition::Invalid(reason), _, _), ..],
    } => { k: [Step::SignalTrap(caller, reason), ..] };
}
