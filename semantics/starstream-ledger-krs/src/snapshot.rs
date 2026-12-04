//! Values at the native ledger snapshot boundary.

use k::builtin::{Bytes, Int, List, Set};

k::sorts! {
    OutputSnapshot;
    MethodHash;
    PreviousInput;
    ModuleSnapshot;
    GlobalValue;
    MemoryData;
    OutputToken;
    TokenOrigin;
}

#[k::constructors(sort = OutputSnapshot, result = k::KResult)]
pub enum Output {
    #[k::syntax("snapshot({contract}, {instance}, {methods}, {storage}, {modules}, {input}, {tokens})")]
    Snapshot {
        contract: Bytes,
        instance: k::builtin::string::String,
        methods: Set<MethodHash>,
        storage: Bytes,
        modules: List<ModuleSnapshot>,
        input: PreviousInput,
        tokens: List<OutputToken>,
    },
}

#[k::constructors(sort = OutputToken, result = k::KResult)]
pub enum Token {
    #[k::syntax("outputToken({contract}, {instance}, {storage}, {origin})")]
    Attached { contract: Bytes, instance: k::builtin::string::String, storage: Bytes, origin: TokenOrigin },
}

#[k::constructors(sort = TokenOrigin, result = k::KResult)]
pub enum TokenSource {
    #[k::syntax("mintedToken({index})")]
    Minted { index: Int },
    #[k::syntax("carriedToken({transaction}, {index})")]
    Carried { transaction: Bytes, index: Int },
}

#[k::constructors(sort = MethodHash, result = k::KResult)]
pub enum Method {
    #[k::syntax("methodHash({first}, {second}, {third}, {fourth})")]
    Hash { first: Int, second: Int, third: Int, fourth: Int },
}

#[k::constructors(sort = PreviousInput, result = k::KResult)]
pub enum Origin {
    #[k::syntax("newCoroutine")]
    New(),
    #[k::syntax("continuedInput({index})")]
    Continued { index: Int },
}

#[k::constructors(sort = ModuleSnapshot, result = k::KResult)]
pub enum Module {
    #[k::syntax("moduleSnapshot({memories}, {globals}, {data})")]
    Snapshot { memories: List<Int>, globals: List<GlobalValue>, data: List<MemoryData> },
}

#[k::constructors(sort = GlobalValue, result = k::KResult)]
pub enum Global {
    #[k::syntax("wasmI32({value})")]
    I32 { value: Int },
    #[k::syntax("wasmI64({value})")]
    I64 { value: Int },
    #[k::syntax("wasmF32({bits})")]
    F32 { bits: Int },
    #[k::syntax("wasmF64({bits})")]
    F64 { bits: Int },
    #[k::syntax("wasmV128({bits})")]
    V128 { bits: Bytes },
}

#[k::constructors(sort = MemoryData, result = k::KResult)]
pub enum Data {
    #[k::syntax("memoryData({memory}, {offset}, {bytes})")]
    Segment { memory: Int, offset: Int, bytes: Bytes },
}
