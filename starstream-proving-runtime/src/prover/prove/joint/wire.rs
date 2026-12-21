use minicbor::{Decode, Encode};

use super::super::wire::{TerminalState, profile, wasm_size};
use super::*;
use crate::prover::verification::program_id;

/// Public proof data. Program images and initial states are selected from the verifier's inputs.
///
/// It is a CBOR map, and [`EncodedTransactionProof`] is an array, so neither decodes as the other.
#[derive(Encode, Decode)]
#[cbor(map)]
pub struct EncodedJointTransactionProof {
    #[n(0)]
    instances: Vec<EncodedInstance>,
    #[n(1)]
    methods: Vec<[u32; 8]>,
    #[n(2)]
    interleaving: EncodedInterleaving,
    #[cbor(n(3), with = "minicbor::bytes")]
    argument: Vec<u8>,
}

#[derive(Encode, Decode)]
struct EncodedInstance {
    #[n(0)]
    coroutine: u32,
    #[n(1)]
    profile: u8,
    #[n(2)]
    program: [u64; 4],
    #[n(3)]
    entry_fref: u32,
    #[n(4)]
    last: TerminalState,
    #[n(5)]
    steps: u32,
    #[n(6)]
    final_ram: Vec<u32>,
}

#[derive(Encode, Decode)]
struct EncodedInterleaving {
    #[n(0)]
    steps: u32,
    #[n(1)]
    final_state: Vec<u64>,
    #[n(2)]
    final_ram: Vec<u32>,
}

impl JointTransactionProof {
    pub fn encode_proof(&self) -> wasmtime::Result<EncodedJointTransactionProof> {
        let instances = self
            .instances
            .iter()
            .map(|i| {
                Ok(EncodedInstance {
                    coroutine: i.coroutine,
                    profile: profile(i.size),
                    program: program_id(&i.program),
                    entry_fref: i.initial.host_callee_fref,
                    last: TerminalState::successful(i.last)?,
                    steps: i.steps,
                    final_ram: i.final_ram.clone(),
                })
            })
            .collect::<wasmtime::Result<_>>()?;
        Ok(EncodedJointTransactionProof {
            instances,
            methods: self.methods.iter().map(|m| m.0).collect(),
            interleaving: EncodedInterleaving {
                steps: self.interleaving.steps,
                final_state: self
                    .interleaving
                    .final_state
                    .iter()
                    .map(|x| x.get())
                    .collect(),
                final_ram: self.interleaving.final_ram.clone(),
            },
            argument: self.argument.clone(),
        })
    }
}

impl EncodedJointTransactionProof {
    pub fn circuit_sizes(&self) -> wasmtime::Result<Vec<WasmSize>> {
        self.instances
            .iter()
            .map(|i| wasm_size(i.profile))
            .collect()
    }

    pub fn decode_proof(
        self,
        expected: &PreparedVerification,
    ) -> wasmtime::Result<JointTransactionProof> {
        let instances = self
            .instances
            .into_iter()
            .map(|i| {
                let size = wasm_size(i.profile)?;
                let (program, initial) =
                    expected.resolve(i.coroutine, size, i.program, i.entry_fref)?;
                Ok(JointWasmInstance {
                    coroutine: i.coroutine,
                    size,
                    program: program.clone(),
                    initial: *initial,
                    last: i.last.into(),
                    steps: i.steps,
                    final_ram: i.final_ram,
                })
            })
            .collect::<wasmtime::Result<_>>()?;
        Ok(JointTransactionProof {
            instances,
            methods: self.methods.into_iter().map(MethodHash).collect(),
            interleaving: RunClaim {
                steps: self.interleaving.steps,
                final_state: canonical_state(&self.interleaving.final_state)?,
                final_ram: self.interleaving.final_ram,
            },
            argument: self.argument,
        })
    }
}
