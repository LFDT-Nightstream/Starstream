//! Canonical outer event encoding shared by native replay and the relation.
//!
//! Events advance the executing coroutine's chain (before control transfer),
//! or the loaded/exported UTXO's chain for storage. Chains start from zero;
//! ABI preloads and phase transitions emit nothing. Bindings must share this schema.
//! Packing follows neo-wasm's EventSequenceBuilder: eight-word blocks, at most
//! one four-field root per block, zero-padding before roots as needed and at
//! event end. Continuation blocks have no extra tag. Roots are already encoded;
//! object-internal hashing is excluded, and unit is four literal zero words.

use crate::{
    BLOCK_SIZE, EventIdentity, FIELD_MODULUS, METHOD_WORDS, Out, ResourceArguments, ResourceHandle,
    StarstreamValue, Step,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum EventKind {
    HasMethod,
    DeclareType,
    HasType,
    Downcast,
    Upcast,
    Attach,
    EnterAttach,
    AssertSignedBy,
    CallCoordinator,
    SetStorage,
    GetStorage,
    GetTokenStorage,
    Mint,
    EnterMint,
    NewUtxo,
    ReceiveNewResourceHandle,
    EnterConstructor,
    YieldBegin,
    RegisterMethod,
    Return,
    CallMethod,
    ReceiveCallResult,
    EnterCall,
    RaiseEffect,
    EnterEffectHandler,
    ExitEffectHandler,
    ResumeEffect,
    PushEffectHandlerFrame,
    AddEffectHandler,
    PopEffectHandlerFrame,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Word {
    Constant(u32),
    ResourceKinds,
    ArgumentHandle(usize),
    Resource,
    Method(usize),
    Argument(usize),
    Result(usize),
    FrameId,
    IsToken,
    TokenInterface,
    Destination,
    MethodPresent,
    TypePresent,
    SourceHandle,
}

impl EventKind {
    #[must_use]
    pub const fn from_tag(tag: u64) -> Option<Self> {
        Some(match tag {
            27 => Self::HasMethod,
            28 => Self::DeclareType,
            29 => Self::HasType,
            30 => Self::Downcast,
            25 => Self::Mint,
            26 => Self::EnterMint,
            24 => Self::GetTokenStorage,
            23 => Self::Upcast,
            21 => Self::Attach,
            22 => Self::EnterAttach,
            1 => Self::NewUtxo,
            2 => Self::EnterConstructor,
            3 => Self::YieldBegin,
            4 => Self::RegisterMethod,
            5 => Self::Return,
            6 => Self::CallMethod,
            7 => Self::EnterCall,
            8 => Self::SetStorage,
            9 => Self::GetStorage,
            10 => Self::RaiseEffect,
            11 => Self::EnterEffectHandler,
            12 => Self::ExitEffectHandler,
            13 => Self::ResumeEffect,
            14 => Self::ReceiveNewResourceHandle,
            15 => Self::ReceiveCallResult,
            16 => Self::PushEffectHandlerFrame,
            17 => Self::AddEffectHandler,
            18 => Self::PopEffectHandlerFrame,
            19 => Self::CallCoordinator,
            20 => Self::AssertSignedBy,
            _ => return None,
        })
    }

    pub fn for_step(step: &Step) -> Option<Self> {
        Some(match step {
            Step::AssertSignedBy { .. } => Self::AssertSignedBy,
            Step::CallCoordinator { .. } => Self::CallCoordinator,
            Step::SetStorage { .. } => Self::SetStorage,
            Step::GetTokenStorage { .. } => Self::GetTokenStorage,
            Step::GetStorage { .. } => Self::GetStorage,
            Step::Mint { .. } => Self::Mint,
            Step::EnterMint { .. } => Self::EnterMint,
            Step::NewUtxo { .. } => Self::NewUtxo,
            Step::ReceiveNewResourceHandle { .. } => Self::ReceiveNewResourceHandle,
            Step::EnterConstructor { .. } => Self::EnterConstructor,
            Step::YieldBegin => Self::YieldBegin,
            Step::RegisterMethod { .. } => Self::RegisterMethod,
            Step::Return { .. } => Self::Return,
            Step::HasMethod { .. } => Self::HasMethod,
            Step::DeclareType { .. } => Self::DeclareType,
            Step::HasType { .. } => Self::HasType,
            Step::Downcast { .. } => Self::Downcast,
            Step::Upcast { .. } => Self::Upcast,
            Step::Attach { .. } => Self::Attach,
            Step::EnterAttach { .. } => Self::EnterAttach,
            Step::CallMethod { .. } => Self::CallMethod,
            Step::ReceiveCallResult { .. } => Self::ReceiveCallResult,
            Step::EnterCall { .. } => Self::EnterCall,
            Step::RaiseEffect { .. } => Self::RaiseEffect,
            Step::EnterEffectHandler { .. } => Self::EnterEffectHandler,
            Step::ExitEffectHandler { .. } => Self::ExitEffectHandler,
            Step::ResumeEffect { .. } => Self::ResumeEffect,
            Step::PushEffectHandlerFrame { .. } => Self::PushEffectHandlerFrame,
            Step::AddEffectHandler { .. } => Self::AddEffectHandler,
            Step::PopEffectHandlerFrame => Self::PopEffectHandlerFrame,
            // these are circuit-only instructions
            Step::SkipEffectHandler
            | Step::PreloadMethod { .. }
            | Step::BeginExecution { .. }
            | Step::ReadAbi { .. }
            | Step::SkipConsumed
            | Step::FinalizeCoordinator
            | Step::FinishTransaction => return None,
        })
    }

    pub const fn tag(self) -> u32 {
        match self {
            Self::NewUtxo => 1,
            Self::EnterConstructor => 2,
            Self::YieldBegin => 3,
            Self::RegisterMethod => 4,
            Self::Return => 5,
            Self::CallMethod => 6,
            Self::HasMethod => 27,
            Self::DeclareType => 28,
            Self::HasType => 29,
            Self::Downcast => 30,
            Self::Upcast => 23,
            Self::Attach => 21,
            Self::EnterAttach => 22,
            Self::EnterCall => 7,
            Self::SetStorage => 8,
            Self::GetStorage => 9,
            Self::GetTokenStorage => 24,
            Self::Mint => 25,
            Self::EnterMint => 26,
            Self::RaiseEffect => 10,
            Self::EnterEffectHandler => 11,
            Self::ExitEffectHandler => 12,
            Self::ResumeEffect => 13,
            Self::ReceiveNewResourceHandle => 14,
            Self::ReceiveCallResult => 15,
            Self::PushEffectHandlerFrame => 16,
            Self::AddEffectHandler => 17,
            Self::PopEffectHandlerFrame => 18,
            Self::CallCoordinator => 19,
            Self::AssertSignedBy => 20,
        }
    }

    pub fn blocks(self) -> Vec<[Word; BLOCK_SIZE]> {
        use Word::*;
        let tag = self.tag();
        let mut words = vec![Constant(tag)];
        let mut last_root_block = None;
        let root = |words: &mut Vec<Word>, last: &mut Option<usize>, argument: bool| {
            if words.len() % BLOCK_SIZE > BLOCK_SIZE - 4 || *last == Some(words.len() / BLOCK_SIZE)
            {
                words.resize(words.len().div_ceil(BLOCK_SIZE) * BLOCK_SIZE, Constant(0));
            }
            *last = Some(words.len() / BLOCK_SIZE);
            words.extend((0..4).map(|i| if argument { Argument(i) } else { Result(i) }));
        };
        match self {
            Self::SetStorage => {
                root(&mut words, &mut last_root_block, true);
                words.extend([IsToken, TokenInterface]);
                words.extend((0..METHOD_WORDS).map(Method));
            }
            Self::GetTokenStorage => {
                root(&mut words, &mut last_root_block, false);
                words.push(TokenInterface);
            }
            Self::GetStorage
            | Self::Return
            | Self::ExitEffectHandler
            | Self::ResumeEffect
            | Self::ReceiveCallResult => root(&mut words, &mut last_root_block, false),
            Self::AssertSignedBy => words.extend([Method(0), Method(1)]),
            Self::ReceiveNewResourceHandle => words.push(Resource),
            Self::YieldBegin | Self::PopEffectHandlerFrame => {}
            Self::PushEffectHandlerFrame => words.push(FrameId),
            Self::RegisterMethod | Self::AddEffectHandler | Self::DeclareType => {
                words.extend((0..METHOD_WORDS).map(Method))
            }
            Self::HasType => {
                words.push(Resource);
                words.extend((0..METHOD_WORDS).map(Method));
                words.push(TypePresent);
            }
            Self::Downcast => {
                words.extend([SourceHandle, Resource]);
                words.extend((0..METHOD_WORDS).map(Method));
            }
            Self::HasMethod => {
                words.push(Resource);
                words.extend((0..METHOD_WORDS).map(Method));
                words.push(MethodPresent);
            }
            Self::Upcast => words.extend([SourceHandle, Resource]),
            Self::Attach => words.extend([Resource, Destination]),
            Self::EnterAttach => words.extend([TokenInterface, Resource]),
            Self::CallMethod => {
                words.push(Resource);
                words.extend((0..METHOD_WORDS).map(Method));
                root(&mut words, &mut last_root_block, true);
            }
            Self::EnterCall
            | Self::RaiseEffect
            | Self::CallCoordinator
            | Self::Mint
            | Self::EnterMint
            | Self::NewUtxo
            | Self::EnterConstructor => {
                words.extend((0..METHOD_WORDS).map(Method));
                root(&mut words, &mut last_root_block, true);
            }
            Self::EnterEffectHandler => {
                words.push(FrameId);
                words.extend((0..METHOD_WORDS).map(Method));
                root(&mut words, &mut last_root_block, true);
            }
        }
        if matches!(self, Self::EnterCall | Self::CallCoordinator) {
            words.push(ResourceKinds);
            words.extend((0..4).map(ArgumentHandle));
        }
        if matches!(self, Self::Return | Self::ReceiveCallResult) {
            words.extend([ResourceKinds, ArgumentHandle(0)]);
        }
        if self == Self::EnterMint {
            words.push(TokenInterface);
        }
        words.resize(words.len().div_ceil(BLOCK_SIZE) * BLOCK_SIZE, Constant(0));
        words.as_chunks::<BLOCK_SIZE>().0.to_vec()
    }

    /// Decode an event using this kind's layout. `expected_identity`, when supplied,
    /// is checked for method, effect, coordinator and constructor identity events.
    /// `entry_handle` is required for `SetStorage` and ignored otherwise:
    /// it is host metadata, absent from the committed blocks.
    pub fn decode(
        &self,
        blocks: &[[u64; BLOCK_SIZE]],
        expected_identity: Option<EventIdentity>,
        entry_handle: Option<ResourceHandle>,
    ) -> Result<Step, EventCodecError> {
        let layout = self.blocks();
        if blocks.len() != layout.len() {
            return Err(EventCodecError::WrongBlockCount {
                expected: layout.len(),
                actual: blocks.len(),
            });
        }
        let mut is_token = false;
        let mut interface = 0;
        let mut source = 0;
        let mut destination = 0;
        let mut resources = ResourceArguments::EMPTY;
        let mut resource = 0_u32;
        let mut frame_id = 0_u32;
        let mut method = [0_u32; METHOD_WORDS];
        let mut argument = [0_u64; 4];
        let mut result = [0_u64; 4];
        let mut present = false;
        for (block_index, (layout_block, block)) in layout.iter().zip(blocks).enumerate() {
            for (word_index, (word, &value)) in layout_block.iter().zip(block).enumerate() {
                if value >= FIELD_MODULUS {
                    return Err(EventCodecError::NonCanonicalField {
                        block: block_index,
                        word: word_index,
                        value,
                    });
                }
                let named = |name: &'static str| {
                    u32::try_from(value).map_err(|_| EventCodecError::NamedArgumentOutOfRange {
                        block: block_index,
                        word: word_index,
                        name,
                        value,
                    })
                };
                match *word {
                    Word::Constant(expected) => {
                        if value != u64::from(expected) {
                            return if (block_index, word_index) == (0, 0) {
                                Err(EventCodecError::WrongDiscriminant {
                                    expected: u64::from(expected),
                                    actual: value,
                                })
                            } else {
                                Err(EventCodecError::UnexpectedConstant {
                                    block: block_index,
                                    word: word_index,
                                    expected: u64::from(expected),
                                    value,
                                })
                            };
                        }
                    }
                    Word::IsToken => {
                        is_token = match value {
                            0 => false,
                            1 => true,
                            _ => {
                                return Err(EventCodecError::NamedArgumentOutOfRange {
                                    block: block_index,
                                    word: word_index,
                                    name: "is_token",
                                    value,
                                });
                            }
                        }
                    }
                    Word::TokenInterface => {
                        interface = named("token_interface")?;
                        if *self == Self::SetStorage && !is_token && interface != 0 {
                            return Err(EventCodecError::UnexpectedConstant {
                                block: block_index,
                                word: word_index,
                                expected: 0,
                                value,
                            });
                        }
                    }
                    Word::ArgumentHandle(i) => resources.handles[i] = named("argument handle")?,
                    Word::ResourceKinds => {
                        resources.kinds = u8::try_from(value).map_err(|_| {
                            EventCodecError::NamedArgumentOutOfRange {
                                block: block_index,
                                word: word_index,
                                name: "resource kinds",
                                value,
                            }
                        })?
                    }
                    Word::MethodPresent | Word::TypePresent => {
                        present = match value {
                            0 => false,
                            1 => true,
                            _ => {
                                return Err(EventCodecError::NamedArgumentOutOfRange {
                                    block: block_index,
                                    word: word_index,
                                    name: if *word == Word::TypePresent {
                                        "type present"
                                    } else {
                                        "method present"
                                    },
                                    value,
                                });
                            }
                        }
                    }
                    Word::SourceHandle => source = named("source")?,
                    Word::Destination => destination = named("destination")?,
                    Word::Resource => resource = named("resource")?,
                    Word::FrameId => frame_id = named("frame_id")?,
                    Word::Method(index) => method[index] = named("method")?,
                    Word::Argument(index) => argument[index] = value,
                    Word::Result(index) => result[index] = value,
                }
            }
        }
        let method = EventIdentity(method);
        if let Some(expected) = expected_identity
            && matches!(
                self,
                EventKind::CallMethod
                    | EventKind::EnterCall
                    | EventKind::RaiseEffect
                    | EventKind::EnterEffectHandler
                    | EventKind::CallCoordinator
                    | EventKind::Mint
                    | EventKind::EnterMint
                    | EventKind::NewUtxo
                    | EventKind::EnterConstructor
            )
            && method != expected
        {
            return Err(EventCodecError::MethodMismatch {
                expected,
                actual: method,
            });
        }

        let argument = StarstreamValue(argument);
        let result = StarstreamValue(result);

        Ok(match self {
            // The coordinator-local handle of a loaded input is host state
            // outside the transcript; the host binds it when it loads the
            // UTXO.
            EventKind::AssertSignedBy => Step::AssertSignedBy {
                key: u64::from(method.0[0]) | (u64::from(method.0[1]) << 32),
            },
            EventKind::CallCoordinator => Step::CallCoordinator {
                resources,
                script: method,
                arguments: argument,
            },
            EventKind::SetStorage => Step::SetStorage {
                kind: if is_token {
                    crate::StorageKind::Token { interface }
                } else {
                    crate::StorageKind::Utxo
                },
                ty: method,
                storage: argument,
                entry_handle: entry_handle.ok_or(EventCodecError::MissingEntryHandle)?,
            },
            EventKind::GetTokenStorage => Step::GetTokenStorage {
                interface,
                storage: Out(result),
            },
            EventKind::GetStorage => Step::GetStorage {
                storage: Out(result),
            },
            EventKind::Mint => Step::Mint {
                constructor: method,
                arguments: argument,
            },
            EventKind::EnterMint => Step::EnterMint {
                constructor: method,
                arguments: argument,
                interface,
            },
            EventKind::NewUtxo => Step::NewUtxo {
                constructor: method,
                arguments: argument,
            },
            EventKind::ReceiveNewResourceHandle => Step::ReceiveNewResourceHandle {
                resource: Out(ResourceHandle(resource)),
            },
            EventKind::EnterConstructor => Step::EnterConstructor {
                constructor: method,
                arguments: argument,
            },
            EventKind::YieldBegin => Step::YieldBegin,
            EventKind::RegisterMethod => Step::RegisterMethod { method },
            EventKind::PushEffectHandlerFrame => Step::PushEffectHandlerFrame { frame_id },
            EventKind::AddEffectHandler => Step::AddEffectHandler { effect: method },
            EventKind::PopEffectHandlerFrame => Step::PopEffectHandlerFrame,
            EventKind::Return => Step::Return {
                resources,
                result: Out(result),
            },
            EventKind::HasMethod => Step::HasMethod {
                resource: ResourceHandle(resource),
                method,
                present: Out(present),
            },
            EventKind::DeclareType => Step::DeclareType { ty: method },
            EventKind::HasType => Step::HasType {
                resource: ResourceHandle(resource),
                ty: method,
                present: Out(present),
            },
            EventKind::Downcast => Step::Downcast {
                source: ResourceHandle(source),
                ty: method,
                result: Out(ResourceHandle(resource)),
            },
            EventKind::Upcast => Step::Upcast {
                source: ResourceHandle(source),
                result: Out(ResourceHandle(resource)),
            },
            EventKind::Attach => Step::Attach {
                token: ResourceHandle(resource),
                destination: ResourceHandle(destination),
            },
            EventKind::EnterAttach => Step::EnterAttach {
                interface,
                destination: ResourceHandle(resource),
            },
            EventKind::CallMethod => Step::CallMethod {
                resource: ResourceHandle(resource),
                method,
                arguments: argument,
            },
            EventKind::ReceiveCallResult => Step::ReceiveCallResult {
                resources,
                result: Out(result),
            },
            EventKind::EnterCall => Step::EnterCall {
                resources,
                method,
                arguments: argument,
            },
            EventKind::RaiseEffect => Step::RaiseEffect {
                effect: method,
                arguments: argument,
            },
            EventKind::EnterEffectHandler => Step::EnterEffectHandler {
                frame_id,
                effect: method,
                arguments: argument,
            },
            EventKind::ExitEffectHandler => Step::ExitEffectHandler {
                result: Out(result),
            },
            EventKind::ResumeEffect => Step::ResumeEffect {
                result: Out(result),
            },
        })
    }
}

pub fn encode(step: &Step) -> Vec<[u64; BLOCK_SIZE]> {
    let Some(kind) = EventKind::for_step(step) else {
        return vec![];
    };

    let frame_id = match step {
        Step::PushEffectHandlerFrame { frame_id } | Step::EnterEffectHandler { frame_id, .. } => {
            *frame_id
        }
        _ => 0,
    };
    let resources = match step {
        Step::CallCoordinator { resources, .. }
        | Step::EnterCall { resources, .. }
        | Step::Return { resources, .. }
        | Step::ReceiveCallResult { resources, .. } => *resources,
        _ => ResourceArguments::EMPTY,
    };
    let signer;
    let (resource, method, argument, result) = match step {
        Step::AssertSignedBy { key } => {
            signer = EventIdentity::from_u64_words([*key, 0, 0, 0]);
            (0, Some(&signer), None, None)
        }
        Step::HasMethod {
            resource, method, ..
        } => (resource.0, Some(method), None, None),
        Step::Upcast { result, .. } => (result.0.0, None, None, None),
        Step::DeclareType { ty } => (0, Some(ty), None, None),
        Step::HasType { resource, ty, .. } => (resource.0, Some(ty), None, None),
        Step::Downcast { ty, result, .. } => (result.0.0, Some(ty), None, None),
        Step::Attach { token, .. } => (token.0, None, None, None),
        Step::EnterAttach { destination, .. } => (destination.0, None, None, None),
        Step::CallCoordinator {
            script, arguments, ..
        } => (0, Some(script), Some(arguments), None),
        Step::SetStorage { ty, storage, .. } => (0, Some(ty), Some(storage), None),
        Step::GetTokenStorage { storage, .. } | Step::GetStorage { storage } => {
            (0, None, None, Some(&storage.0))
        }
        Step::PreloadMethod { .. }
        | Step::BeginExecution { .. }
        | Step::ReadAbi { .. }
        | Step::SkipConsumed
        | Step::SkipEffectHandler
        | Step::FinalizeCoordinator
        | Step::FinishTransaction => unreachable!(),
        Step::Mint {
            constructor,
            arguments,
        }
        | Step::EnterMint {
            constructor,
            arguments,
            ..
        }
        | Step::NewUtxo {
            constructor,
            arguments,
        }
        | Step::EnterConstructor {
            constructor,
            arguments,
        } => (0, Some(constructor), Some(arguments), None),
        Step::ReceiveNewResourceHandle { resource } => (resource.0.0, None, None, None),
        Step::YieldBegin => (0, None, None, None),
        Step::RegisterMethod { method } => (0, Some(method), None, None),
        Step::PushEffectHandlerFrame { .. } | Step::PopEffectHandlerFrame => (0, None, None, None),
        Step::AddEffectHandler { effect } => (0, Some(effect), None, None),
        Step::Return { result, .. } => (0, None, None, Some(&result.0)),
        Step::CallMethod {
            resource,
            method,
            arguments,
        } => (resource.0, Some(method), Some(arguments), None),
        Step::ReceiveCallResult { result, .. } => (0, None, None, Some(&result.0)),
        Step::EnterCall {
            method, arguments, ..
        } => (0, Some(method), Some(arguments), None),
        Step::RaiseEffect { effect, arguments }
        | Step::EnterEffectHandler {
            effect, arguments, ..
        } => (0, Some(effect), Some(arguments), None),
        Step::ExitEffectHandler { result, .. } => (0, None, None, Some(&result.0)),
        Step::ResumeEffect { result } => (0, None, None, Some(&result.0)),
    };
    kind.blocks()
        .into_iter()
        .map(|block| {
            block.map(|word| match word {
                Word::ResourceKinds => u64::from(resources.kinds),
                Word::ArgumentHandle(i) => u64::from(resources.handles[i]),
                Word::Constant(x) => u64::from(x),
                Word::IsToken => u64::from(matches!(
                    step,
                    Step::SetStorage {
                        kind: crate::StorageKind::Token { .. },
                        ..
                    }
                )),
                Word::TokenInterface => match step {
                    Step::EnterMint { interface, .. }
                    | Step::GetTokenStorage { interface, .. }
                    | Step::SetStorage {
                        kind: crate::StorageKind::Token { interface },
                        ..
                    }
                    | Step::EnterAttach { interface, .. } => u64::from(*interface),
                    _ => 0,
                },
                Word::SourceHandle => match step {
                    Step::Upcast { source, .. } | Step::Downcast { source, .. } => {
                        u64::from(source.0)
                    }
                    _ => unreachable!(),
                },
                Word::Destination => match step {
                    Step::Attach { destination, .. } => u64::from(destination.0),
                    _ => unreachable!(),
                },
                Word::Resource => u64::from(resource),
                Word::MethodPresent => u64::from(matches!(
                    step,
                    Step::HasMethod {
                        present: Out(true),
                        ..
                    }
                )),
                Word::TypePresent => u64::from(matches!(
                    step,
                    Step::HasType {
                        present: Out(true),
                        ..
                    }
                )),
                Word::FrameId => u64::from(frame_id),
                Word::Method(i) => u64::from(method.unwrap().0[i]),
                Word::Argument(i) => argument.unwrap().0[i],
                Word::Result(i) => result.unwrap().0[i],
            })
        })
        .collect()
}

/// Failure to decode or dispatch an absorbed block assignment.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum EventCodecError {
    #[error("SetStorage requires a host-supplied entry resource handle")]
    MissingEntryHandle,
    #[error("expected {expected} blocks from the static template, found {actual}")]
    WrongBlockCount { expected: usize, actual: usize },

    #[error("block {block}, word {word}: non-canonical Goldilocks value {value}")]
    NonCanonicalField {
        block: usize,
        word: usize,
        value: u64,
    },

    #[error("expected discriminant {expected}, found {actual}")]
    WrongDiscriminant { expected: u64, actual: u64 },

    #[error("block {block}, word {word}: expected constant {expected}, found {value}")]
    UnexpectedConstant {
        block: usize,
        word: usize,
        expected: u64,
        value: u64,
    },

    #[error("block {block}, word {word}: named argument {name} does not fit in u32: {value}")]
    NamedArgumentOutOfRange {
        block: usize,
        word: usize,
        name: &'static str,
        value: u64,
    },

    #[error("committed method {actual:?} differs from the template's {expected:?}")]
    MethodMismatch {
        expected: EventIdentity,
        actual: EventIdentity,
    },
}

#[cfg(test)]
mod test {
    use crate::{
        EventIdentity, FIELD_MODULUS, MethodHash, Out, ResourceArguments, ResourceHandle,
        StarstreamValue, Step,
        events::{EventCodecError, EventKind, encode},
    };

    const METHOD: MethodHash = MethodHash([1, 2, 3, 4, 5, 6, 7, 8]);
    const ROOT: StarstreamValue = StarstreamValue([11, 12, 13, 14]);
    const OTHER: StarstreamValue = StarstreamValue([21, 22, 23, 24]);

    fn program_steps() -> Vec<Step> {
        vec![
            Step::SetStorage {
                kind: crate::StorageKind::Utxo,
                ty: METHOD,
                storage: ROOT,
                entry_handle: ResourceHandle(7),
            },
            Step::SetStorage {
                kind: crate::StorageKind::Token { interface: 3 },
                ty: METHOD,
                storage: OTHER,
                entry_handle: ResourceHandle(8),
            },
            Step::GetStorage { storage: Out(ROOT) },
            Step::GetTokenStorage {
                interface: 3,
                storage: Out(ROOT),
            },
            Step::NewUtxo {
                constructor: METHOD,
                arguments: ROOT,
            },
            Step::ReceiveNewResourceHandle {
                resource: Out(ResourceHandle(7)),
            },
            Step::EnterConstructor {
                constructor: METHOD,
                arguments: ROOT,
            },
            Step::YieldBegin,
            Step::RegisterMethod { method: METHOD },
            Step::HasMethod {
                resource: ResourceHandle(7),
                method: METHOD,
                present: Out(true),
            },
            Step::HasMethod {
                resource: ResourceHandle(7),
                method: METHOD,
                present: Out(false),
            },
            Step::Upcast {
                source: ResourceHandle(7),
                result: Out(ResourceHandle(8)),
            },
            Step::DeclareType { ty: METHOD },
            Step::HasType {
                resource: ResourceHandle(7),
                ty: METHOD,
                present: Out(true),
            },
            Step::HasType {
                resource: ResourceHandle(7),
                ty: METHOD,
                present: Out(false),
            },
            Step::Downcast {
                source: ResourceHandle(8),
                ty: METHOD,
                result: Out(ResourceHandle(8)),
            },
            Step::Attach {
                token: ResourceHandle(10),
                destination: ResourceHandle(8),
            },
            Step::EnterAttach {
                interface: 3,
                destination: ResourceHandle(19),
            },
            Step::Return {
                resources: ResourceArguments::EMPTY,
                result: Out(ROOT),
            },
            Step::CallMethod {
                resource: ResourceHandle(7),
                method: METHOD,
                arguments: ROOT,
            },
            Step::ReceiveCallResult {
                resources: ResourceArguments::EMPTY,
                result: Out(OTHER),
            },
            Step::EnterCall {
                resources: ResourceArguments::EMPTY,
                method: METHOD,
                arguments: ROOT,
            },
            Step::RaiseEffect {
                effect: METHOD,
                arguments: ROOT,
            },
            Step::EnterEffectHandler {
                frame_id: 3,
                effect: METHOD,
                arguments: ROOT,
            },
            Step::ExitEffectHandler { result: Out(OTHER) },
            Step::ResumeEffect { result: Out(OTHER) },
            Step::PushEffectHandlerFrame { frame_id: 3 },
            Step::AddEffectHandler { effect: METHOD },
            Step::PopEffectHandlerFrame,
        ]
    }

    fn expected_identity(step: &Step) -> Option<EventIdentity> {
        match step {
            Step::CallMethod { method, .. }
            | Step::EnterCall { method, .. }
            | Step::NewUtxo {
                constructor: method,
                ..
            }
            | Step::EnterConstructor {
                constructor: method,
                ..
            }
            | Step::RaiseEffect { effect: method, .. }
            | Step::EnterEffectHandler { effect: method, .. } => Some(*method),
            _ => None,
        }
    }

    #[test]
    fn every_program_event_round_trips_through_its_template() {
        for step in program_steps() {
            let kind = EventKind::for_step(&step).unwrap();
            let expected_identity = expected_identity(&step);
            let encoded = encode(&step);
            assert_eq!(encoded.len(), kind.blocks().len(), "{step:?}");
            assert_eq!(encoded[0][0], kind.tag() as u64, "{step:?}");
            let entry_handle = match &step {
                Step::SetStorage { entry_handle, .. } => Some(*entry_handle),
                _ => None,
            };
            assert_eq!(
                kind.decode(&encoded, expected_identity, entry_handle)
                    .unwrap(),
                step
            );
        }
    }

    #[test]
    fn storage_handle_is_host_metadata_not_committed_data() {
        let first = Step::SetStorage {
            kind: crate::StorageKind::Utxo,
            ty: METHOD,
            storage: ROOT,
            entry_handle: ResourceHandle(7),
        };
        let second = Step::SetStorage {
            kind: crate::StorageKind::Utxo,
            ty: METHOD,
            storage: ROOT,
            entry_handle: ResourceHandle(9),
        };
        let blocks = encode(&first);
        assert_eq!(blocks, encode(&second));
        assert_eq!(
            EventKind::SetStorage.decode(&blocks, None, None),
            Err(EventCodecError::MissingEntryHandle)
        );
        assert_eq!(
            EventKind::SetStorage
                .decode(&blocks, None, Some(ResourceHandle(9)))
                .unwrap(),
            second
        );
    }

    #[test]
    fn split_method_events_keep_one_root_per_block() {
        let step = Step::CallMethod {
            resource: ResourceHandle(7),
            method: METHOD,
            arguments: ROOT,
        };
        assert_eq!(
            encode(&step),
            [[6, 7, 1, 2, 3, 4, 5, 6], [7, 8, 11, 12, 13, 14, 0, 0],]
        );
        let resume = Step::ReceiveCallResult {
            resources: ResourceArguments::EMPTY,
            result: Out(OTHER),
        };
        assert_eq!(encode(&resume), [[15, 21, 22, 23, 24, 0, 0, 0]]);
    }

    #[test]
    fn handler_entry_commits_frame_id_before_effect() {
        let step = Step::EnterEffectHandler {
            frame_id: 9,
            effect: METHOD,
            arguments: ROOT,
        };
        assert_eq!(
            encode(&step),
            [[11, 9, 1, 2, 3, 4, 5, 6], [7, 8, 11, 12, 13, 14, 0, 0]]
        );
        assert_eq!(
            encode(&Step::PushEffectHandlerFrame { frame_id: 9 }),
            [[16, 9, 0, 0, 0, 0, 0, 0]]
        );
        assert_eq!(
            encode(&Step::PopEffectHandlerFrame),
            [[18, 0, 0, 0, 0, 0, 0, 0]]
        );
    }

    #[test]
    fn rejects_the_wrong_number_of_blocks() {
        let step = Step::EnterCall {
            resources: ResourceArguments::EMPTY,
            method: METHOD,
            arguments: ROOT,
        };
        let encoded = encode(&step);
        assert_eq!(
            EventKind::for_step(&step)
                .unwrap()
                .decode(&encoded[..1], None, None),
            Err(EventCodecError::WrongBlockCount {
                expected: 3,
                actual: 1
            })
        );
    }

    #[test]
    fn rejects_nonzero_padding_and_foreign_discriminants() {
        let step = Step::Return {
            resources: ResourceArguments::EMPTY,
            result: Out(ROOT),
        };
        let kind = EventKind::for_step(&step).unwrap();
        let mut encoded = encode(&step);
        encoded[0][7] = 9;
        assert_eq!(
            kind.decode(&encoded, None, None),
            Err(EventCodecError::UnexpectedConstant {
                block: 0,
                word: 7,
                expected: 0,
                value: 9
            })
        );
        let mut encoded = encode(&step);
        encoded[0][0] = 6;
        assert_eq!(
            kind.decode(&encoded, None, None),
            Err(EventCodecError::WrongDiscriminant {
                expected: 5,
                actual: 6
            })
        );
    }

    #[test]
    fn has_method_rejects_a_non_boolean_result() {
        let mut blocks = encode(&Step::HasMethod {
            resource: ResourceHandle(7),
            method: METHOD,
            present: Out(false),
        });
        assert_eq!(blocks.len(), 2);
        blocks[1][2] = 2;
        assert_eq!(
            EventKind::HasMethod.decode(&blocks, None, None),
            Err(EventCodecError::NamedArgumentOutOfRange {
                block: 1,
                word: 2,
                name: "method present",
                value: 2,
            })
        );
    }

    #[test]
    fn rejects_named_words_that_do_not_fit_the_wasm_encoding() {
        let step = Step::ReceiveNewResourceHandle {
            resource: Out(ResourceHandle(7)),
        };
        let mut encoded = encode(&step);
        encoded[0][1] = 1 << 40;
        let kind = EventKind::for_step(&step).unwrap();
        assert_eq!(
            kind.decode(&encoded, None, None),
            Err(EventCodecError::NamedArgumentOutOfRange {
                block: 0,
                word: 1,
                name: "resource",
                value: 1 << 40
            })
        );
        let root_step = Step::Return {
            resources: ResourceArguments::EMPTY,
            result: Out(ROOT),
        };
        let mut encoded = encode(&root_step);
        encoded[0][1] = FIELD_MODULUS;
        assert_eq!(
            EventKind::Return.decode(&encoded, None, None),
            Err(EventCodecError::NonCanonicalField {
                block: 0,
                word: 1,
                value: FIELD_MODULUS
            })
        );
    }

    #[test]
    fn rejects_committed_methods_that_differ_from_the_template() {
        let step = Step::EnterCall {
            resources: ResourceArguments::EMPTY,
            method: METHOD,
            arguments: ROOT,
        };
        let other = MethodHash([9; 8]);
        let encoded = encode(&step);

        assert_eq!(
            EventKind::EnterCall.decode(&encoded, Some(other), None),
            Err(EventCodecError::MethodMismatch {
                expected: other,
                actual: METHOD
            })
        );
    }
}
