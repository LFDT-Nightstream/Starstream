mod execution;
mod prove;
mod runtime;
mod templates;
mod verification;

pub use execution::{
    CapturedExecution, check_captured_transaction, decode_captured_execution,
    decode_captured_instance, decode_captured_transaction,
};
pub use pgl_wasm::nebula::WasmSize;
pub use pgl_wasm::{WasmTraceSink, WasmtimeTraceRegistry};

pub use prove::{
    EncodedJointTransactionProof, EncodedTransactionProof, Engine, JointProofTimings,
    JointTransactionProof, JointTransactionProver, JointWasmInstance, ProofPhaseTimings,
    ProofSizes, ProofTimings, TransactionProof, TransactionProver, WasmInstanceProof, WasmProof,
    WasmProofContext, WasmProofTimings,
};
pub use runtime::{enable_tracing, register_tracing_component};
pub use templates::{
    ComponentTemplates, FLAT_VALUE_SCHEMA_TAG, build_component_templates, constructor_identity,
    flat_value_root, value_schema,
};
pub use verification::{PreparedVerification, VerificationProgram, prepare_verification};
