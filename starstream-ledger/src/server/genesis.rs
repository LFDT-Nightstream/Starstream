use std::collections::{BTreeMap, HashMap};
use std::sync::Arc;

use anyhow::{Context as _, ensure};
use bytes::Bytes;
use ed25519_dalek::{SigningKey, VerifyingKey};

use crate::CardanoCtx;
use crate::client::build_transaction_envelope;
use crate::genesis::{Genesis, build_genesis};
use crate::server::{Ledger, configure_wasmtime};

impl Ledger {
    /// Create a new ledger whose genesis transactions are produced by the
    /// scripts of `genesis`, resolving contracts in `imported` by their digest,
    /// and signed with `key`, which is required if there are any scripts and
    /// rejected otherwise, with the nonces `1`, `2` and so on. Genesis scripts
    /// must not require signers.
    ///
    /// The engines running the genesis scripts and the ledger are built from
    /// `config`, configured with [`crate::configure_wasmtime`] and
    /// [`configure_wasmtime`] respectively.
    #[allow(clippy::too_many_arguments)]
    pub async fn with_genesis(
        mut config: wasmtime::Config,
        max_requests: u32,
        fuel: u64,
        network: impl Into<Arc<str>>,
        admin: VerifyingKey,
        key: Option<SigningKey>,
        genesis: Genesis,
        imported: &HashMap<[u8; 32], Bytes>,
        cardano: CardanoCtx,
    ) -> anyhow::Result<Self> {
        let network = network.into();
        let genesis = if genesis.scripts.is_empty() {
            ensure!(
                key.is_none(),
                "a genesis signing key was given, but genesis has no scripts"
            );
            Vec::default()
        } else {
            let key = key.context("genesis has scripts, but no genesis signing key was given")?;
            let mut genesis_config = config.clone();
            crate::configure_wasmtime(&mut genesis_config);
            let engine = wasmtime::Engine::new(&genesis_config)?;
            let signer = key.verifying_key().to_bytes();
            let transactions = build_genesis(&engine, genesis, imported, cardano).await?;
            let mut envelopes = Vec::with_capacity(transactions.len());
            for (nonce, mut transaction) in (1..).zip(transactions) {
                ensure!(
                    transaction.required_signers.is_empty(),
                    "genesis transaction {nonce} requires signers"
                );
                transaction.nonces = BTreeMap::from([(signer, nonce)]);
                let envelope = build_transaction_envelope(key.clone(), &*network, transaction)?;
                envelopes.push(Bytes::from(envelope));
            }
            envelopes
        };
        configure_wasmtime(&mut config);
        let engine = wasmtime::Engine::new(&config)?;
        Ok(Self::new(
            engine,
            max_requests,
            fuel,
            network,
            admin,
            genesis,
            cardano,
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn genesis_key_is_required_only_by_scripts() {
        use crate::genesis::GenesisScript;

        let admin = SigningKey::from_bytes(&[1; 32]).verifying_key();
        let key = SigningKey::from_bytes(&[2; 32]);
        let Err(err) = Ledger::with_genesis(
            wasmtime::Config::default(),
            1,
            1,
            "test",
            admin,
            Some(key),
            Genesis::default(),
            &HashMap::default(),
            CardanoCtx::default(),
        )
        .await
        else {
            panic!("genesis key without scripts accepted");
        };
        assert_eq!(
            err.to_string(),
            "a genesis signing key was given, but genesis has no scripts"
        );

        let genesis = Genesis {
            scripts: vec![GenesisScript {
                contract: "contract".into(),
                script: "script".into(),
                args: Vec::default(),
            }],
        };
        let Err(err) = Ledger::with_genesis(
            wasmtime::Config::default(),
            1,
            1,
            "test",
            admin,
            None,
            genesis,
            &HashMap::default(),
            CardanoCtx::default(),
        )
        .await
        else {
            panic!("genesis scripts without key accepted");
        };
        assert_eq!(
            err.to_string(),
            "genesis has scripts, but no genesis signing key was given"
        );
    }
}
