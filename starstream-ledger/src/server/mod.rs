//! Starstream ledger server.

#![cfg_attr(not(all(feature = "http", feature = "tcp")), allow(dead_code))]

use core::sync::atomic::AtomicU64;
use core::time::Duration;

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use bytes::{Bytes, BytesMut};
use ed25519_dalek::VerifyingKey;
use starstream_runtime::{
    CoordinationScriptImport, StarstreamCtx, TokenImport, UtxoImport,
    get_coordination_script_instance_import, token_imports, utxo_imports,
};
use tokio::sync::{RwLock, Semaphore};
use tracing::error;
use wasmtime::component::{Component, ResourceTable};
use wasmtime::error::Context as _;

use crate::cose::read_envelope;
use crate::wrpc::bindings;
use crate::wrpc::bindings::starstream::ledger::types::GetError;
use crate::{Action, Block, CardanoCtx, Message, TransactionOutput, parse_digest};

#[cfg(feature = "genesis")]
mod genesis;
#[cfg(feature = "http")]
mod http;
mod runtime;
mod wit;

#[cfg(feature = "http")]
pub use http::build_text_response;

/// Default maximum amount of concurrent requests.
pub const DEFAULT_MAX_REQUESTS: u16 = u16::MAX;

/// Default fuel available to each UTXO method call over `/rpc`.
pub const DEFAULT_FUEL: u64 = 1_000_000_000;

/// Default time a client connection may stall before it is closed.
pub const DEFAULT_IO_TIMEOUT: Duration = Duration::from_secs(30);

/// Configure `engine_config` for the engine of a [Ledger].
pub fn configure_wasmtime(engine_config: &mut wasmtime::Config) -> &mut wasmtime::Config {
    crate::configure_wasmtime(engine_config);
    engine_config.consume_fuel(true)
}

/// The ledger-side state of an account, identified by its Ed25519 public key.
///
/// Publishing charges the balance one unit per byte of envelope. Publishing and
/// signing a transaction must carry a nonce strictly greater than `last_nonce`.
#[derive(Debug, Default)]
struct Account {
    /// Account balance.
    pub balance: AtomicU64,
    /// Last nonce used by the account.
    pub last_nonce: AtomicU64,
}

#[derive(Debug)]
struct AdminAccount {
    key: VerifyingKey,
    /// Last nonce used by admin account.
    /// This nonce is not taken into account for publish or transaction actions.
    last_nonce: AtomicU64,
}

#[derive(Debug, Default)]
struct Ctx {
    table: ResourceTable,
    starstream: StarstreamCtx,
    cardano: CardanoCtx,
}

#[derive(Debug)]
struct UtxoCtx {
    methods: HashSet<(u64, u64, u64, u64)>,
}

struct Contract {
    wasm: Bytes,
    envelope: Bytes,
    utxo_wits: HashMap<Box<str>, (Bytes, Bytes)>,
}

/// Reference to a transaction output.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
struct OutputRef {
    transaction: [u8; 32],
    index: u32,
}

#[derive(Clone, Debug)]
struct Utxo {
    /// The output that created the coroutine this output is the tip of.
    coroutine: OutputRef,
    output: Arc<TransactionOutput>,
}

#[derive(Clone, Debug)]
struct Transaction {
    outputs: Vec<Option<Utxo>>,
    envelope: Bytes,
    encoded: Bytes,
}

/// Starstream ledger
pub struct Ledger {
    engine: wasmtime::Engine,
    /// Blocks by height, the first of which, at height `0`, is genesis.
    blocks: RwLock<Vec<Block>>,
    contracts: RwLock<HashMap<[u8; 32], Arc<Contract>>>,
    accounts: RwLock<HashMap<VerifyingKey, Account>>,
    transactions: RwLock<HashMap<[u8; 32], Transaction>>,
    /// Tips of the unspent coroutines, keyed by the output that created them.
    coroutines: RwLock<HashMap<OutputRef, OutputRef>>,
    admin: AdminAccount,
    /// Digests of the genesis transactions, in order.
    genesis: Box<[[u8; 32]]>,
    network: Arc<str>,
    cardano: CardanoCtx,
    max_requests: u32,
    permits: Semaphore,
    fuel: u64,
}

impl Ledger {
    /// Create a new ledger.
    ///
    /// Each UTXO method call over `/rpc` runs with `fuel` units of fuel.
    /// `engine` must be configured with [`configure_wasmtime`].
    ///
    /// `genesis` are the envelopes of the genesis transactions, which make up
    /// block `0`. Their nonces are recorded like those of any transaction.
    ///
    /// Panics if a genesis envelope is invalid, is bound to another network or
    /// does not hold a transaction, or if a genesis transaction has inputs,
    /// requires signers, does not carry exactly one nonce per signer, each
    /// higher than the signer's last one, or has an output that continues an
    /// input.
    pub fn new(
        engine: wasmtime::Engine,
        max_requests: u32,
        fuel: u64,
        network: impl Into<Arc<str>>,
        admin: VerifyingKey,
        genesis: impl IntoIterator<Item = Bytes>,
        cardano: CardanoCtx,
    ) -> Self {
        let max_requests = usize::try_from(max_requests)
            .unwrap_or(Semaphore::MAX_PERMITS)
            .min(Semaphore::MAX_PERMITS);
        let admin = AdminAccount {
            key: admin,
            last_nonce: AtomicU64::default(),
        };
        let mut accounts: HashMap<VerifyingKey, Account> = HashMap::default();
        let mut transactions = HashMap::default();
        let mut coroutines = HashMap::default();
        let mut digests = Vec::default();
        let mut actions = Vec::default();
        let network = network.into();
        for envelope in genesis {
            let (signers, payload) =
                read_envelope(&envelope).expect("failed to read genesis envelope");
            assert_eq!(
                *payload.network, *network,
                "genesis envelope is bound to another network"
            );
            let Message::Transaction(transaction) = payload.message else {
                panic!("genesis envelope does not hold a transaction");
            };
            assert!(
                transaction.inputs.is_empty(),
                "genesis transaction has inputs"
            );
            assert!(
                transaction.required_signers.is_empty(),
                "genesis transaction requires signers"
            );
            for (key, nonce) in &transaction.nonces {
                let signer = signers
                    .iter()
                    .find(|signer| signer.as_bytes() == key)
                    .expect("genesis transaction nonce has no signer");
                let last_nonce = accounts.entry(*signer).or_default().last_nonce.get_mut();
                assert!(
                    nonce > last_nonce,
                    "genesis transaction nonce is not higher than its signer's last one"
                );
                *last_nonce = *nonce;
            }
            for signer in &signers {
                assert!(
                    transaction.nonces.contains_key(signer.as_bytes()),
                    "genesis transaction signer has no nonce"
                );
            }
            for output in &transaction.outputs {
                assert_eq!(output.input, None, "genesis output continues an input");
            }
            let digest = transaction
                .digest()
                .expect("failed to compute genesis transaction digest");
            let transaction = bindings::starstream::ledger::types::Transaction::from(transaction);
            let mut encoded = BytesMut::default();
            wrpc::pack((Ok::<_, GetError>(&transaction),), &mut encoded)
                .expect("failed to encode genesis transaction");
            let outputs = (0..)
                .zip(transaction.outputs)
                .map(|(index, output)| {
                    let coroutine = OutputRef {
                        transaction: digest,
                        index,
                    };
                    coroutines.insert(coroutine, coroutine);
                    Some(Utxo {
                        coroutine,
                        output: Arc::new(output.into()),
                    })
                })
                .collect();
            let transaction = Transaction {
                outputs,
                envelope: envelope.clone(),
                encoded: encoded.freeze(),
            };
            transactions.insert(digest, transaction);
            digests.push(digest);
            actions.push(Action::Transaction(envelope));
        }
        Self {
            engine,
            blocks: RwLock::new(vec![Block {
                actions: actions.into(),
            }]),
            contracts: RwLock::default(),
            accounts: RwLock::new(accounts),
            transactions: RwLock::new(transactions),
            coroutines: RwLock::new(coroutines),
            admin,
            genesis: digests.into(),
            network,
            cardano,
            max_requests: max_requests as _,
            permits: Semaphore::new(max_requests),
            fuel,
        }
    }

    async fn compile(
        &self,
        imports: &mut HashMap<Box<str>, starstream_runtime::Contract<Ctx>>,
        external_id: Option<&str>,
        wasm: &[u8],
    ) -> wasmtime::Result<starstream_runtime::Contract<Ctx>> {
        struct ContractLookup<'a>(&'a mut HashMap<Box<str>, starstream_runtime::Contract<Ctx>>);
        impl starstream_runtime::ContractLookup<Ctx> for ContractLookup<'_> {
            fn get_contract(
                &self,
                external_id: &str,
            ) -> wasmtime::Result<starstream_runtime::Contract<Ctx>> {
                let contract = self.0.get(external_id).with_context(|| {
                    error!(external_id, "unresolved contract import");
                    format!("contract identified by `external-id` `{external_id}` not found")
                })?;
                Ok(contract.clone())
            }
        }

        let component =
            Component::from_binary(&self.engine, wasm).context("failed to compile component")?;
        let ty = component.component_type();
        // TODO: Ignore script imports
        let script_instance = get_coordination_script_instance_import(&self.engine, &ty);
        let script_external_ids = script_instance.as_ref().map(|instance| {
            instance.coordination_scripts().map(|import| {
                import.map(|CoordinationScriptImport { external_id, .. }| external_id)
            })
        });
        let utxo_external_ids = utxo_imports(&self.engine, &ty)
            .map(|import| import.map(|UtxoImport { external_id, .. }| external_id));
        let token_external_ids = token_imports(&self.engine, &ty)
            .map(|import| import.map(|TokenImport { external_id, .. }| external_id));
        let external_ids: HashSet<_> = utxo_external_ids
            .chain(token_external_ids)
            .chain(script_external_ids.into_iter().flatten())
            .collect::<wasmtime::Result<_>>()?;
        for external_id in external_ids {
            if imports.contains_key(external_id) {
                continue;
            }
            let digest = parse_digest(external_id).with_context(|| {
                format!("failed to parse `external-id` `{external_id}` as multibase multihash")
            })?;
            let wasm = {
                let contracts = self.contracts.read().await;
                let contract = contracts.get(&digest).with_context(|| {
                    format!("contract identifed by `external-id` {external_id} not found")
                })?;
                contract.wasm.clone()
            };
            let contract = Box::pin(self.compile(imports, Some(external_id), &wasm)).await?;
            imports.insert(external_id.into(), contract);
        }
        starstream_runtime::Contract::new(&component, external_id, ContractLookup(imports))
    }
}
