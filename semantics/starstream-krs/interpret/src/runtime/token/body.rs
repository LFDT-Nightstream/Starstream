//! Evaluate source-defined token bodies in the ordinary guest machine.

use super::{
    Control as TransferControl, KnownLiveToken, State, TokenOwner, TokenState, Transition,
};
use crate::guest::Guest;
use crate::image::{
    AggregateType, Application, Arguments, Code, EntryCode, EvaluatedValue, Expression,
    HasDeclaration, LinkedDeclaration, LinkedEntry, LookupDeclaration, Members, Program,
    RuntimeValue, ValueData, ValueType, ValueTypes, ZeroStorage,
};
use crate::runtime::invocation::{UsesResourceHandle, ValidInvocation};
use crate::runtime::observation::{Event, InstanceEvent};
use crate::runtime::utxo::Instance;
use crate::runtime::{
    Activation, Destination, DestinationKind, Environment, Receiver, Step, Target,
};
use k::builtin::{Bool, Int, List, Map, bool, kequal, list, map, string};
use starstream_typed_ast::aggregate::{
    EnumVariant, Field, Payload, RecordField, Variant, VariantPayload,
};
use starstream_typed_ast::call::{Callee, DeclId, DeclKind, DeclarationId};
use starstream_typed_ast::token::{TokenAction, TokenOperation};
use starstream_typed_ast::{Parameter, TypedParameter};

k::sorts! { TokenBodyStep: k::KItem; MintContext; BurnContext; }

#[k::constructors(sort = MintContext, result = k::KResult, internal)]
pub enum MintFrom {
    #[k::syntax("#guestMintContext({caller}, {destination}, {activation})")]
    Guest {
        caller: Receiver,
        destination: Destination,
        activation: Activation,
    },
    #[k::syntax("#hostMintContext")]
    Host(),
}

#[k::constructors(sort = BurnContext, result = k::KResult, internal)]
pub enum BurnFrom {
    #[k::syntax("#guestBurnContext({caller}, {destination}, {activation})")]
    Guest {
        caller: Receiver,
        destination: Destination,
        activation: Activation,
    },
    #[k::syntax("#hostBurnContext")]
    Host(),
}

#[k::constructors(sort = TokenBodyStep, result = k::KResult, internal)]
pub enum Frame {
    #[k::syntax("#resolveTokenMint({context}, {constructor}, {entry}, {arguments})")]
    Mint {
        context: MintContext,
        constructor: DeclarationId,
        entry: LinkedDeclaration,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("#completeTokenMint({context}, {id}, {token})")]
    FinishMint {
        context: MintContext,
        id: Int,
        token: DeclarationId,
    },
    #[k::syntax(
        "#resolveTokenBurn({context}, {target}, {entry}, {id}, {state}, {arguments}, {valid})"
    )]
    Burn {
        context: BurnContext,
        target: DeclarationId,
        entry: LinkedDeclaration,
        id: Int,
        state: TokenState,
        arguments: List<RuntimeValue>,
        valid: Bool,
    },
    #[k::syntax("#completeTokenBurn({context}, {id}, {index}, {token})")]
    FinishBurn {
        context: BurnContext,
        id: Int,
        index: Int,
        token: DeclarationId,
    },
    #[k::syntax("#returnTokenBurn({context}, {id}, {index}, {ty}, {value})")]
    BurnResult {
        context: BurnContext,
        id: Int,
        index: Int,
        ty: ValueType,
        value: RuntimeValue,
    },
    #[k::syntax(
        "#completeTokenTransfer({caller}, {id}, {index}, {action}, {utxo}, {owner}, {destination}, {activation})"
    )]
    FinishTransfer {
        caller: Receiver,
        id: Int,
        index: Int,
        action: TokenOperation,
        utxo: Int,
        owner: TokenOwner,
        destination: Destination,
        activation: Activation,
    },
}

#[k::function(partial, internal)]
pub fn FreshTokenHandle(
    tokens: k::Term<Map<Int, TokenState>>,
    candidate: k::Term<Int>,
) -> k::Term<Int>;

#[k::function(partial, internal)]
pub fn InitialTokenState(
    index: k::Term<Int>,
    declaration: k::Term<DeclarationId>,
    layout: k::Term<LinkedDeclaration>,
) -> k::Term<TokenState>;

#[k::function(
    total,
    underspecified = "only declared token layouts reach HasCallback",
    internal
)]
pub fn HasCallback(
    layout: k::Term<LinkedDeclaration>,
    action: k::Term<TokenOperation>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn CallbackEntry(
    layout: k::Term<LinkedDeclaration>,
    action: k::Term<TokenOperation>,
) -> k::Term<LinkedDeclaration>;

#[k::function(partial, internal)]
pub fn ReadTokenField(
    token: k::Term<TokenState>,
    field: k::Term<string::String>,
) -> k::Term<RuntimeValue>;

#[k::function(partial, internal)]
pub fn WriteTokenField(
    token: k::Term<TokenState>,
    field: k::Term<string::String>,
    value: k::Term<RuntimeValue>,
) -> k::Term<TokenState>;

#[k::function(partial, internal)]
pub fn SetTokenOwner(token: k::Term<TokenState>, owner: k::Term<TokenOwner>)
-> k::Term<TokenState>;

#[k::function(total, internal)]
pub fn ValidBurn(entry: k::Term<LinkedDeclaration>, state: k::Term<TokenState>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn ValueParameters(parameters: k::Term<List<TypedParameter>>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn HoldsHandle(ty: k::Term<ValueType>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn MembersHoldHandle(members: k::Term<ValueTypes>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn FieldsHoldHandle(fields: k::Term<List<RecordField>>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn VariantsHoldHandle(variants: k::Term<List<EnumVariant>>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn PayloadHoldsHandle(payload: k::Term<VariantPayload>) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn ValidBurnArguments(
    parameters: k::Term<List<TypedParameter>>,
    body: k::Term<Code>,
    arguments: k::Term<List<RuntimeValue>>,
    instances: k::Term<Map<Int, Instance>>,
    tokens: k::Term<Map<Int, TokenState>>,
) -> k::Term<Bool> {
    if ValueParameters(parameters) {
        ValidInvocation(
            LinkedEntry::Code(parameters, body),
            arguments,
            instances,
            tokens,
        )
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn IsBurnTarget(target: k::Term<DeclarationId>) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn AvailableBurn(
    image: k::Term<Program>,
    target: k::Term<DeclarationId>,
    tokens: k::Term<Map<Int, TokenState>>,
    id: k::Term<Int>,
) -> k::Term<Bool> {
    if IsBurnTarget(target) && HasDeclaration(image, target) {
        KnownLiveToken(tokens, id)
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn BurnEntryEvents(
    context: k::Term<BurnContext>,
    id: k::Term<Int>,
    index: k::Term<Int>,
    target: k::Term<DeclarationId>,
    arguments: k::Term<List<RuntimeValue>>,
) -> k::Term<List<InstanceEvent>>;

#[k::function(total, internal)]
pub fn MintEntryEvents(
    context: k::Term<MintContext>,
    id: k::Term<Int>,
    index: k::Term<Int>,
    target: k::Term<DeclarationId>,
    arguments: k::Term<List<RuntimeValue>>,
) -> k::Term<List<InstanceEvent>>;

#[k::function(partial, internal)]
pub fn ObserveHostMint(id: k::Term<Int>, token: k::Term<TokenState>) -> k::Term<InstanceEvent>;

#[k::function(total, internal)]
pub fn CompletedTransfer(
    caller: k::Term<Receiver>,
    id: k::Term<Int>,
    index: k::Term<Int>,
    action: k::Term<TokenOperation>,
    utxo: k::Term<Int>,
) -> k::Term<InstanceEvent>;

k::equations! {
    for FreshTokenHandle;
    #[k::requires(map::in_keys(candidate, tokens))]
    occupied_token_handle: (tokens, candidate) => FreshTokenHandle(tokens, candidate + 1);
    #[k::requires(!map::in_keys(candidate, tokens))]
    available_token_handle: (tokens, candidate) => candidate;
}

k::equations! {
    for InitialTokenState;
    zeroed_token_storage: (index, declaration, LinkedEntry::Token(fields, _)) =>
        State::Declared(index, declaration, ZeroStorage(fields), super::Owner::Detached());
}

k::equations! {
    for HasCallback;
    linked_callback: (LinkedEntry::Token(_, callbacks), action) => map::in_keys(action, callbacks);
}

k::equations! {
    for CallbackEntry;
    select_callback: (LinkedEntry::Token(_, callbacks), action) => map::get(callbacks, action);
}

k::equations! {
    for ReadTokenField;
    read_declared_token_field: (State::Declared(_, _, storage, _), field) => map::get(storage, field);
    read_burning_token_field: (State::Burning(_, _, storage), field) => map::get(storage, field);
}

k::equations! {
    for WriteTokenField;
    write_declared_token_field: (State::Declared(index, declaration, storage, owner), field, value) =>
        State::Declared(index, declaration, map::update(storage, field, value), owner);
    write_burning_token_field: (State::Burning(index, declaration, storage), field, value) =>
        State::Burning(index, declaration, map::update(storage, field, value));
}

k::equations! {
    for SetTokenOwner;
    replace_token_owner: (State::Declared(index, declaration, storage, _), owner) =>
        State::Declared(index, declaration, storage, owner);
}

k::equations! {
    for ValidBurn;
    declared_burn_receiver: (LinkedEntry::TokenMember(token, _, _), State::Declared(_, declaration, _, _)) =>
        kequal::eq(token, declaration);
    #[k::equation(owise)]
    invalid_burn_receiver: (_, _) => false;
}

k::equations! {
    for ValueParameters;
    no_parameters: ([]) => true;
    scalar_parameter: ([Parameter::Parameter(_, _, _), rest @ ..]) => ValueParameters(rest);
    #[k::requires(!HoldsHandle(ty))]
    value_parameter: ([Parameter::Value(_, _, ty), rest @ ..]) => ValueParameters(rest);
    #[k::equation(owise)]
    handle_parameter: (_) => false;
}

k::equations! {
    for HoldsHandle;
    tuple_holds_handle: (AggregateType::Tuple(members)) => MembersHoldHandle(members);
    record_holds_handle: (AggregateType::Record(fields)) => FieldsHoldHandle(fields);
    enum_holds_handle: (AggregateType::Enum(_, variants)) => VariantsHoldHandle(variants);
    resource_handle: (AggregateType::Resource(_)) => true;
    abi_handle: (AggregateType::Abi(_)) => true;
    #[k::equation(owise)]
    other_type: (ty) => UsesResourceHandle(ty);
}

k::equations! {
    for MembersHoldHandle;
    member_holds_handle: (Members::More(head, rest)) =>
        bool::or(HoldsHandle(head), MembersHoldHandle(rest));
    no_members: (Members::End()) => false;
}

k::equations! {
    for FieldsHoldHandle;
    field_holds_handle: ([Field::Named(_, ty), rest @ ..]) =>
        bool::or(HoldsHandle(ty), FieldsHoldHandle(rest));
    no_fields: ([]) => false;
}

k::equations! {
    for VariantsHoldHandle;
    variant_holds_handle: ([Variant::Case(_, payload), rest @ ..]) =>
        bool::or(PayloadHoldsHandle(payload), VariantsHoldHandle(rest));
    no_variants: ([]) => false;
}

k::equations! {
    for PayloadHoldsHandle;
    unit_payload: (Payload::Unit()) => false;
    tuple_payload: (Payload::Tuple(members)) => MembersHoldHandle(members);
    record_payload: (Payload::Record(fields)) => FieldsHoldHandle(fields);
}

k::equations! {
    for IsBurnTarget;
    burn_export: (DeclId::Declared(_, DeclKind::TokenBurn(), _)) => true;
    #[k::equation(owise)]
    other_export: (_) => false;
}

k::equations! {
    for MintEntryEvents;
    enter_guest_mint: (MintFrom::Guest(caller, _, _), id, index, constructor, arguments) => [
        Event::TokenMintStarted(caller, id, index, constructor, arguments),
        Event::Enter(Target::Token(id), constructor, arguments),
    ];
    enter_host_mint: (MintFrom::Host(), id, _, constructor, arguments) =>
        list::item(Event::Enter(Target::Token(id), constructor, arguments));
}

k::equations! {
    for ObserveHostMint;
    host_mint_checkpoint: (id, State::Declared(index, declaration, storage, owner)) =>
        Event::HostTokenMinted(id, index, declaration, storage, owner);
}

k::equations! {
    for BurnEntryEvents;
    enter_guest_burn: (BurnFrom::Guest(caller, _, _), id, index, target, arguments) => [
        Event::TokenBurnStarted(caller, id, index, target), Event::Enter(Target::Token(id), target, arguments),
    ];
    enter_host_burn: (BurnFrom::Host(), id, _, target, arguments) => [Event::Enter(Target::Token(id), target, arguments)];
}

k::equations! {
    for CompletedTransfer;
    completed_attach: (caller, id, index, TokenAction::Attach(), utxo) => Event::TokenAttached(caller, id, index, utxo);
    completed_detach: (caller, id, index, TokenAction::Detach(), utxo) => Event::TokenDetached(caller, id, index, utxo);
}

k::rules! {
    for Guest;
    use Environment::Activation;
    use EvaluatedValue::Value;
    use Step::{Apply, Evaluate, Execute, Resolve, Returned, SignalTrap, Trapped};
    use Target::Token;

    #[k::requires(HasDeclaration(image, constructor))]
    resolve_token_mint: {
        k: [Apply(caller, Application::Call(Callee::TokenMint(constructor), _), Arguments::End(), args, destination, activation), ..], image,
    } => {
        k: [Frame::Mint(MintFrom::Guest(caller, destination, activation),
            constructor, LookupDeclaration(image, constructor), args), ..],
    };
    #[k::requires(!HasDeclaration(image, constructor))]
    missing_token_mint: {
        k: [Apply(caller, Application::Call(Callee::TokenMint(constructor), _), Arguments::End(), _, _, _), ..], image,
    } => { k: [SignalTrap(caller, "unlinked-token-mint"), ..] };
    #[k::requires(ValidInvocation(LinkedEntry::Code(parameters, body), args, instances, tokens))]
    enter_token_mint: {
        k: [Frame::Mint(context, constructor, LinkedEntry::TokenMember(token, parameters, body), args), ..],
        image, instances, tokens, next_token_index: index, instance_events,
    } => {
        k: [Execute(Token(FreshTokenHandle(tokens, index)), body, Activation(args, map::empty())),
            Frame::FinishMint(context, FreshTokenHandle(tokens, index), token), ..],
        tokens: map::update(tokens, FreshTokenHandle(tokens, index), InitialTokenState(index, token, LookupDeclaration(image, token))),
        next_token_index: index + 1,
        instance_events: list::concat(instance_events,
            MintEntryEvents(context, FreshTokenHandle(tokens, index), index, constructor, args)),
    };
    #[k::requires(!ValidInvocation(LinkedEntry::Code(parameters, body), args, instances, tokens))]
    invalid_token_mint_arguments: {
        k: [Frame::Mint(MintFrom::Guest(caller, _, _), _, LinkedEntry::TokenMember(_, parameters, body), args), ..],
        instances, tokens,
    } => { k: [SignalTrap(caller, "invalid-token-mint-arguments"), ..] };
    finish_token_mint: {
        k: [Returned(Token(id), AggregateType::Unit(), ValueData::Unit()),
            Frame::FinishMint(MintFrom::Guest(caller, destination, activation), id, token), ..],
        instance_events,
    } => {
        k: [Evaluate(caller, Value(ValueData::TokenHandle(id)), destination, activation), ..],
        instance_events: list::concat(instance_events, list::concat(
            list::item(Event::Return(Token(id), AggregateType::Unit(), ValueData::Unit())),
            list::item(Event::Receive(caller, Token(id), AggregateType::ConcreteToken(token), ValueData::TokenHandle(id))))),
    };
    finish_host_token_mint: {
        k: [Returned(Token(id), AggregateType::Unit(), ValueData::Unit()),
            Frame::FinishMint(MintFrom::Host(), id, token), ..], tokens, instance_events,
    } => {
        k: [Returned(Token(id), AggregateType::ConcreteToken(token), ValueData::TokenHandle(id)), ..],
        instance_events: list::concat(instance_events, list::concat(
            list::item(Event::Return(Token(id), AggregateType::Unit(), ValueData::Unit())),
            list::item(ObserveHostMint(id, map::get(tokens, id))))),
    };
    unwind_failed_mint: {
        k: [Trapped(), Frame::FinishMint(_, _, _), ..],
    } => { k: [Trapped(), ..] };

    #[k::requires(AvailableBurn(image, target, tokens, id))]
    resolve_token_burn: {
        k: [Apply(caller, Application::Call(Callee::TokenBurn(target), _), Arguments::End(),
            [ValueData::TokenHandle(id), args @ ..], destination, activation), ..], image, tokens,
    } => {
        k: [Frame::Burn(BurnFrom::Guest(caller, destination, activation),
            target, LookupDeclaration(image, target), id, map::get(tokens, id), args,
            ValidBurn(LookupDeclaration(image, target), map::get(tokens, id))), ..],
    };
    #[k::requires(AvailableBurn(image, target, tokens, id))]
    resolve_host_token_burn: {
        k: [TransferControl::BurnFromHost(id, target, args), ..], image, tokens,
    } => {
        k: [Frame::Burn(BurnFrom::Host(), target, LookupDeclaration(image, target), id,
            map::get(tokens, id), args, ValidBurn(LookupDeclaration(image, target), map::get(tokens, id))), ..],
    };
    #[k::requires(!AvailableBurn(image, target, tokens, id))]
    unavailable_host_token_burn: {
        k: [TransferControl::BurnFromHost(id, target, _), ..], image, tokens,
    } => { k: [SignalTrap(Token(id), "unavailable-token-burn"), ..] };
    #[k::rule(owise)]
    unavailable_token_burn: {
        k: [Apply(caller, Application::Call(Callee::TokenBurn(_), _), Arguments::End(), _, _, _), ..],
    } => { k: [SignalTrap(caller, "unavailable-token-burn"), ..] };
    invalid_token_burn_receiver: {
        k: [Frame::Burn(BurnFrom::Guest(caller, _, _), _, _, _, _, _, false), ..],
    } => { k: [SignalTrap(caller, "invalid-token-burn-receiver"), ..] };
    invalid_host_token_burn_receiver: {
        k: [Frame::Burn(BurnFrom::Host(), _, _, id, _, _, false), ..],
    } => { k: [SignalTrap(Token(id), "invalid-token-burn-receiver"), ..] };
    #[k::requires(ValidBurnArguments(parameters, body, args, instances, tokens))]
    enter_token_burn: {
        k: [Frame::Burn(context, target, LinkedEntry::TokenMember(token, parameters, body),
            id, State::Declared(index, token, storage, _), args, true), ..],
        instances, tokens, instance_events,
    } => {
        k: [Execute(Token(id), body, Activation(args, map::empty())),
            Frame::FinishBurn(context, id, index, token), ..],
        tokens: map::update(tokens, id, State::Burning(index, token, storage)),
        instance_events: list::concat(instance_events, BurnEntryEvents(context, id, index, target, args)),
    };
    #[k::requires(!ValidBurnArguments(parameters, body, args, instances, tokens))]
    invalid_token_burn_arguments: {
        k: [Frame::Burn(BurnFrom::Guest(caller, _, _), _, LinkedEntry::TokenMember(_, parameters, body), _, _, args, true), ..],
        instances, tokens,
    } => { k: [SignalTrap(caller, "invalid-token-burn-arguments"), ..] };
    finish_token_burn: {
        k: [Returned(Token(id), ty, value), Frame::FinishBurn(context, id, index, token), ..],
        tokens, instance_events,
    } => {
        k: [Frame::BurnResult(context, id, index, ty, value), ..],
        tokens: map::update(tokens, id, State::Burned(index, token)),
        instance_events: list::concat(instance_events, list::item(Event::Return(Token(id), ty, value))),
    };
    resume_guest_after_burn: {
        k: [Frame::BurnResult(BurnFrom::Guest(caller, destination, activation), id, index, ty, value), ..],
        instance_events,
    } => {
        k: [Evaluate(caller, Value(value), destination, activation), ..],
        instance_events: list::concat(instance_events, list::concat(
            list::item(Event::TokenBurned(caller, id, index)),
            list::item(Event::Receive(caller, Token(id), ty, value)))),
    };
    return_host_burn: {
        k: [Frame::BurnResult(BurnFrom::Host(), id, _, ty, value), ..],
    } => { k: [Returned(Token(id), ty, value), ..] };
    unwind_failed_burn: {
        k: [Trapped(), Frame::FinishBurn(_, id, index, token), ..], tokens,
    } => {
        k: [Trapped(), ..],
        tokens: map::update(tokens, id, State::Burned(index, token)),
    };

    read_token_storage: {
        k: [Resolve(Token(id), Expression::Load(field), destination, activation), ..], tokens,
    } => { k: [Evaluate(Token(id), Value(ReadTokenField(map::get(tokens, id), field)), destination, activation), ..] };
    write_token_storage: {
        k: [Evaluate(Token(id), Value(value), DestinationKind::Write(field, next), activation), ..], tokens, instance_events,
    } => {
        k: [Execute(Token(id), next, activation), ..],
        tokens: map::update(tokens, id, WriteTokenField(map::get(tokens, id), field, value)),
        instance_events: list::concat(instance_events, list::item(Event::TokenWrite(id, field, value))),
    };

    #[k::requires(HasCallback(LookupDeclaration(image, declaration), action))]
    enter_token_callback: {
        k: [TransferControl::Transfer(caller, Transition::Callback(id, index, declaration, action, utxo, resource, owner), destination, activation), ..],
        image, instance_events,
    } => {
        k: [Execute(Token(id), EntryCode(CallbackEntry(LookupDeclaration(image, declaration), action)),
            Activation([ValueData::Handle(utxo, resource)], map::empty())),
            Frame::FinishTransfer(caller, id, index, action, utxo, owner, destination, activation), ..],
        instance_events: list::concat(instance_events, list::item(Event::TokenCallbackEntered(caller, id, index, action, utxo))),
    };
    #[k::requires(!HasCallback(LookupDeclaration(image, declaration), action))]
    missing_token_callback: {
        k: [TransferControl::Transfer(caller, Transition::Callback(_, _, declaration, action, _, _, _), _, _), ..], image,
    } => { k: [SignalTrap(caller, "unlinked-token-callback"), ..] };
    finish_token_callback: {
        k: [Returned(Token(id), AggregateType::Unit(), ValueData::Unit()),
            Frame::FinishTransfer(caller, id, index, action, utxo, owner, destination, activation), ..], tokens, instance_events,
    } => {
        k: [Evaluate(caller, Value(ValueData::Unit()), destination, activation), ..],
        tokens: map::update(tokens, id, SetTokenOwner(map::get(tokens, id), owner)),
        instance_events: list::concat(instance_events, list::concat(
            list::item(Event::Return(Token(id), AggregateType::Unit(), ValueData::Unit())),
            list::item(CompletedTransfer(caller, id, index, action, utxo)))),
    };
    unwind_failed_token_callback: {
        k: [Trapped(), Frame::FinishTransfer(_, _, _, _, _, _, _, _), ..],
    } => { k: [Trapped(), ..] };

}
