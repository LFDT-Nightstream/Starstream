use anyhow::{Context as _, ensure};
use bytes::Bytes;
use sha2::{Digest as _, Sha256};
use starstream_ledger::client::runtime::Client;
use starstream_ledger::{Transaction, TransactionInput, TransactionOutput};

pub(super) struct ProofFixture<'a> {
    pub(super) wasm: &'a [u8],
    pub(super) previous: Option<&'a Transaction>,
}

impl Client for ProofFixture<'_> {
    async fn get_contract(&self, digest: [u8; 32]) -> anyhow::Result<Bytes> {
        ensure!(
            <[u8; 32]>::from(Sha256::digest(self.wasm)) == digest,
            "unknown fixture contract"
        );
        Ok(Bytes::copy_from_slice(self.wasm))
    }

    async fn get_input_utxo(&self, input: &TransactionInput) -> anyhow::Result<TransactionOutput> {
        let previous = self.previous.context("missing previous transaction")?;
        let digest = previous.digest()?;
        ensure!(input.transaction == digest, "unknown fixture transaction");
        previous
            .outputs
            .get(input.index as usize)
            .cloned()
            .context("unknown fixture output")
    }
}

pub(super) const AUTHORIZED_AMOUNT: &str = include_str!("authorized_amount.star");
