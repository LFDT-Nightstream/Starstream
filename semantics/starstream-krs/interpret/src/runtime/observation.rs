//! Guest observations with coordinator- and resource-local process attribution.

use super::Receiver;
use super::token::TokenOwner;
use crate::host::{HostReply, HostRequest};
use crate::image::{Capabilities, RuntimeValue, ValueType};
use k::builtin::{Int, List, Map, string};
use starstream_typed_ast::call::DeclarationId;
use starstream_typed_ast::effect::EffectIdentity;
use starstream_typed_ast::token::TokenOperation;

k::sorts! { InstanceEvent; ApplicationEvent; }

#[k::constructors(sort = InstanceEvent, result = k::KResult, internal)]
pub enum Event {
    #[k::syntax("#guestEnter({process}, {target}, {arguments})")]
    Enter {
        process: Receiver,
        target: DeclarationId,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("#guestCall({caller}, {callee}, {target}, {arguments})")]
    Call {
        caller: Receiver,
        callee: Receiver,
        target: DeclarationId,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("#guestReturn({process}, {ty}, {value})")]
    Return {
        process: Receiver,
        ty: ValueType,
        value: RuntimeValue,
    },
    #[k::syntax("#guestReceive({caller}, {callee}, {ty}, {value})")]
    Receive {
        caller: Receiver,
        callee: Receiver,
        ty: ValueType,
        value: RuntimeValue,
    },
    #[k::syntax("#guestTrap({process}, {kind})")]
    Trap {
        process: Receiver,
        kind: string::String,
    },
    #[k::syntax("#guestHostRequested({process}, {request})")]
    HostRequested {
        process: Receiver,
        request: HostRequest,
    },
    #[k::syntax("#guestHostReplied({process}, {reply})")]
    HostReplied { process: Receiver, reply: HostReply },
    #[k::syntax("#guestLoad({handle}, {resource}, {storage}, {methods})")]
    Load {
        handle: Int,
        resource: DeclarationId,
        storage: Map<string::String, RuntimeValue>,
        methods: Capabilities,
    },
    #[k::syntax("#guestCreate({caller}, {handle}, {constructor}, {arguments})")]
    Create {
        caller: Receiver,
        handle: Int,
        constructor: DeclarationId,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("#guestWrite({handle}, {field}, {value})")]
    Write {
        handle: Int,
        field: string::String,
        value: RuntimeValue,
    },
    #[k::syntax("#guestSuspend({handle}, {point}, {methods})")]
    Suspend {
        handle: Int,
        point: Int,
        methods: Capabilities,
    },
    #[k::syntax("#guestRetire({handle})")]
    Retire { handle: Int },
    #[k::syntax("#guestTokenLoaded({id}, {index}, {interface}, {storage}, {owner})")]
    TokenLoaded {
        id: Int,
        index: Int,
        interface: Int,
        storage: RuntimeValue,
        owner: TokenOwner,
    },
    #[k::syntax("#guestDeclaredTokenLoaded({id}, {index}, {declaration}, {storage}, {owner})")]
    DeclaredTokenLoaded {
        id: Int,
        index: Int,
        declaration: DeclarationId,
        storage: Map<string::String, RuntimeValue>,
        owner: TokenOwner,
    },
    #[k::syntax("#guestTokenMintStarted({process}, {id}, {index}, {constructor}, {arguments})")]
    TokenMintStarted {
        process: Receiver,
        id: Int,
        index: Int,
        constructor: DeclarationId,
        arguments: List<RuntimeValue>,
    },
    /// The token state exposed to the embedding after the mint body returns.
    #[k::syntax("#hostTokenMinted({id}, {index}, {declaration}, {storage}, {owner})")]
    HostTokenMinted {
        id: Int,
        index: Int,
        declaration: DeclarationId,
        storage: Map<string::String, RuntimeValue>,
        owner: TokenOwner,
    },
    #[k::syntax("#guestTokenBurnStarted({process}, {id}, {index}, {target})")]
    TokenBurnStarted {
        process: Receiver,
        id: Int,
        index: Int,
        target: DeclarationId,
    },
    #[k::syntax("#guestTokenBurned({process}, {id}, {index})")]
    TokenBurned {
        process: Receiver,
        id: Int,
        index: Int,
    },
    #[k::syntax("#guestTokenWrite({id}, {field}, {value})")]
    TokenWrite {
        id: Int,
        field: string::String,
        value: RuntimeValue,
    },
    #[k::syntax("#guestTokenCallbackEntered({caller}, {id}, {index}, {operation}, {utxo})")]
    TokenCallbackEntered {
        caller: Receiver,
        id: Int,
        index: Int,
        operation: TokenOperation,
        utxo: Int,
    },
    #[k::syntax("#guestTokenAttached({process}, {id}, {index}, {destination})")]
    TokenAttached {
        process: Receiver,
        id: Int,
        index: Int,
        destination: Int,
    },
    #[k::syntax("#guestTokenDetached({process}, {id}, {index}, {source})")]
    TokenDetached {
        process: Receiver,
        id: Int,
        index: Int,
        source: Int,
    },
    #[k::syntax("#guestOpenEffectScope({process}, {effects})")]
    OpenEffectScope {
        process: Receiver,
        effects: List<EffectIdentity>,
    },
    #[k::syntax("#guestCloseEffectScope({process})")]
    CloseEffectScope { process: Receiver },
    #[k::syntax("#guestRaiseEffect({process}, {effect}, {arguments})")]
    RaiseEffect {
        process: Receiver,
        effect: EffectIdentity,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("#guestEnterEffect({process}, {effect}, {arguments})")]
    EnterEffect {
        process: Receiver,
        effect: EffectIdentity,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("#guestReturnEffect({process}, {effect}, {ty}, {value})")]
    ReturnEffect {
        process: Receiver,
        effect: EffectIdentity,
        ty: ValueType,
        value: RuntimeValue,
    },
    #[k::syntax("#guestResumeEffect({process}, {effect}, {ty}, {value})")]
    ResumeEffect {
        process: Receiver,
        effect: EffectIdentity,
        ty: ValueType,
        value: RuntimeValue,
    },
}

#[k::constructors(sort = ApplicationEvent, result = k::KResult, internal)]
pub enum Emission {
    #[k::syntax("#guestEmit({process}, {declaration}, {values})")]
    Emit {
        process: Receiver,
        declaration: DeclarationId,
        values: List<RuntimeValue>,
    },
}
