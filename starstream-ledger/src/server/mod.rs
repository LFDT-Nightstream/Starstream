//! Starstream ledger server.

use core::pin::pin;
use core::sync::atomic::AtomicU64;
use core::time::Duration;

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use anyhow::ensure;
use bytes::Bytes;
use ed25519_dalek::VerifyingKey;
use futures::{Stream, StreamExt as _};
use starstream_runtime::{
    CoordinationScriptImport, StarstreamCtx, TokenImport, UtxoImport,
    get_coordination_script_instance_import, token_imports, utxo_imports,
};
use tokio::sync::{RwLock, Semaphore};
use tracing::error;
use wasmtime::component::{Component, ResourceTable};
use wasmtime::error::Context as _;

use crate::server::wit::UtxoWit;
use crate::{Block, CardanoCtx, CoroutineId, TransactionOutput, encode_digest, parse_digest};

mod http;
mod runtime;
mod wit;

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
    utxo_wits: HashMap<Box<str>, UtxoWit>,
}

/// Reference to a transaction output.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
struct OutputRef {
    transaction: [u8; 32],
    index: u32,
}

/// Token minted as the `index`-th token of `transaction`.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
struct TokenRef {
    transaction: [u8; 32],
    index: u32,
}

#[derive(Clone, Debug)]
struct Transaction {
    outputs: Vec<Option<Arc<TransactionOutput>>>,
    envelope: Bytes,
    encoded: Bytes,
}

/// Starstream ledger
pub struct Ledger {
    engine: wasmtime::Engine,
    blocks: RwLock<Vec<Block>>,
    contracts: RwLock<HashMap<[u8; 32], Arc<Contract>>>,
    accounts: RwLock<HashMap<VerifyingKey, Account>>,
    transactions: RwLock<HashMap<[u8; 32], Transaction>>,
    /// Tips of the unspent coroutines.
    coroutines: RwLock<HashMap<CoroutineId, OutputRef>>,
    /// Coroutines holding the unspent tokens.
    tokens: RwLock<HashMap<TokenRef, CoroutineId>>,
    admin: AdminAccount,
    network: Arc<str>,
    cardano: CardanoCtx,
    #[cfg(feature = "tcp")]
    max_requests: u32,
    permits: Semaphore,
    fuel: u64,
    allow_unprovable: bool,
}

impl Ledger {
    /// Create a new ledger from a stream of `blocks` from height 0, admitting
    /// the signed envelopes of each in order like posted ones, as one block.
    ///
    /// Fails if `blocks` fails or an envelope is rejected.
    /// Each UTXO method call over `/rpc` runs with `fuel` units of fuel.
    /// Unless `allow_unprovable` is set, publishing rejects contracts the proof system does not support.
    /// `engine` must be configured with [`configure_wasmtime`].
    #[allow(clippy::too_many_arguments)]
    pub async fn new(
        engine: wasmtime::Engine,
        max_requests: u32,
        fuel: u64,
        allow_unprovable: bool,
        network: impl Into<Arc<str>>,
        admin: VerifyingKey,
        blocks: impl Stream<Item = std::io::Result<Vec<Bytes>>>,
        cardano: CardanoCtx,
    ) -> anyhow::Result<Self> {
        let max_requests = usize::try_from(max_requests)
            .unwrap_or(Semaphore::MAX_PERMITS)
            .min(Semaphore::MAX_PERMITS);
        let admin = AdminAccount {
            key: admin,
            last_nonce: AtomicU64::default(),
        };
        let mut ledger = Self {
            engine,
            blocks: RwLock::default(),
            contracts: RwLock::default(),
            accounts: RwLock::default(),
            transactions: RwLock::default(),
            coroutines: RwLock::default(),
            tokens: RwLock::default(),
            admin,
            network: network.into(),
            cardano,
            #[cfg(feature = "tcp")]
            max_requests: max_requests as _,
            permits: Semaphore::new(max_requests),
            fuel,
            allow_unprovable,
        };
        let mut blocks = pin!(blocks.enumerate());
        while let Some((i, envelopes)) = blocks.next().await {
            let envelopes = envelopes.context("failed to decode the ledger state")?;
            ensure!(!envelopes.is_empty(), "block {i} is empty");
            let height = ledger.blocks.get_mut().len();
            for (j, envelope) in envelopes.into_iter().enumerate() {
                ledger
                    .admit_envelope(envelope)
                    .await
                    .with_context(|| format!("failed to admit envelope {j} of block {i}"))?;
            }
            let blocks = ledger.blocks.get_mut();
            let actions = blocks
                .drain(height..)
                .flat_map(|block| block.actions)
                .collect();
            blocks.push(Block { actions });
        }
        Ok(ledger)
    }

    async fn compile(
        &self,
        imports: &mut HashMap<[u8; 32], starstream_runtime::Contract<Ctx>>,
        digest: &[u8; 32],
        wasm: &[u8],
    ) -> wasmtime::Result<starstream_runtime::Contract<Ctx>> {
        struct ContractLookup<'a>(&'a mut HashMap<[u8; 32], starstream_runtime::Contract<Ctx>>);
        impl starstream_runtime::ContractLookup<Ctx> for ContractLookup<'_> {
            fn get_contract(
                &self,
                external_id: &str,
            ) -> wasmtime::Result<starstream_runtime::Contract<Ctx>> {
                let digest = parse_digest(external_id).with_context(|| {
                    format!("failed to parse `external-id` `{external_id}` as a digest")
                })?;
                let contract = self.0.get(&digest).with_context(|| {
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
            let digest = parse_digest(external_id).with_context(|| {
                format!("failed to parse `external-id` `{external_id}` as a digest")
            })?;
            if imports.contains_key(&digest) {
                continue;
            }
            let wasm = {
                let contracts = self.contracts.read().await;
                let contract = contracts.get(&digest).with_context(|| {
                    format!("contract identifed by `external-id` {external_id} not found")
                })?;
                contract.wasm.clone()
            };
            let contract = Box::pin(self.compile(imports, &digest, &wasm)).await?;
            imports.insert(digest, contract);
        }
        let external_id = encode_digest(digest);
        starstream_runtime::Contract::new(&component, &external_id, ContractLookup(imports))
    }
}
