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

pub(super) const AUTHORIZED_AMOUNT: &str = r#"
        abi Amount {
            fn amount() -> u64;
            fn spend();
            effect Authorize(owner: u64);
            event Observed(pub value: u64);
        }
        utxo StoredAmount {
            storage {
                let mut balance: u64;
                let mut owner: u64;
            }
            main fn new(pub value: u64, pub recipient: u64) {
                balance = value;
                owner = recipient;
                yield(Amount);
            }
            impl Amount {
                fn amount() -> u64 { return balance; }
                fn spend() {
                    raise Authorize(owner);
                    resume;
                }
            }
        }
        script fn create() { let instance = StoredAmount::new(100, 42); }
        script fn spend(instance: StoredAmount) {
            let value = instance.amount();
            emit Observed(value);
            try {
                instance.spend();
            } with Authorize(owner) {
            }
        }
        script fn denied(instance: StoredAmount) {
            instance.spend();
        }
        "#;
