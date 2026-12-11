//! Starstream ledger client.

use core::iter::zip;

use std::collections::{BTreeMap, HashMap};
use std::fs;
use std::io::Write as _;
use std::path::{Path, PathBuf};

use anyhow::{Context as _, bail, ensure};
use bytes::{Bytes, BytesMut};
use clap::{Parser, Subcommand};
use ed25519_dalek::{SigningKey, VerifyingKey};
use http::Uri;
use rand_core::OsRng;
use sha2::{Digest as _, Sha256};
use starstream_ledger::client::http::{Client, Transport};
use starstream_ledger::client::runtime::{
    self, Client as _, Ctx, call_coordination_script, compile_contract, resolve_utxo_results,
};
use starstream_ledger::client::{
    build_fund_envelope, build_publish_envelope, build_transaction_envelope,
};
use starstream_ledger::cose::read_envelope;
use starstream_ledger::{
    APPLICATION_WASM, CardanoCtx, CoroutineId, Fund, Publish, TokenId, Transaction,
    TransactionInput, TransactionOutput, encode_digest, encode_state, parse_digest,
};
use starstream_runtime::ScriptValueType;
use tokio::try_join;
use tokio_util::codec::Encoder as _;
use tracing::{info, warn};
use wasm_wave::wasm::WasmFunc as _;
use wasmtime::Store;
use wasmtime::component::Val;
use wrpc::Invoke;
use zeroize::Zeroizing;

#[cfg(feature = "proving")]
mod proving;

#[cfg(feature = "tcp")]
mod tcp;

#[cfg(target_os = "wasi")]
mod wasi;

#[cfg(all(feature = "tcp", target_os = "wasi"))]
compile_error!("the `tcp` feature is not supported on WASI");

#[cfg(not(any(feature = "tcp", target_os = "wasi")))]
compile_error!("the `tcp` feature is required outside of WASI");

#[derive(Debug, Parser)]
#[command(version, about)]
/// Execute a Starstream mock ledger action against a node.
pub struct Args {
    /// Base URL of the ledger HTTP API.
    #[arg(
        long,
        global = true,
        value_name = "URL",
        env = "STARSTREAM_LEDGER_URL",
        default_value = "http://[::1]:9000/"
    )]
    url: Uri,

    /// Time an idle connection to the node is kept open for reuse, in seconds.
    #[cfg(feature = "tcp")]
    #[arg(long, global = true, value_name = "SECONDS", default_value_t = 15)]
    pool_idle_timeout: u64,

    #[command(subcommand)]
    command: Command,
}

#[derive(Debug, Subcommand)]
enum Command {
    /// Manage accounts.
    #[command(subcommand)]
    Account(AccountCommand),

    /// Query the ledger admin.
    #[command(subcommand)]
    Admin(AdminCommand),

    /// Query ledger blocks.
    #[command(subcommand)]
    Block(BlockCommand),

    /// Manage published contracts.
    #[command(subcommand)]
    Contract(ContractCommand),

    /// Query coroutines.
    #[command(subcommand)]
    Coroutine(CoroutineCommand),

    /// Query tokens.
    #[command(subcommand)]
    Token(TokenCommand),

    /// Compute the digest of a file.
    Digest {
        /// Path to the file.
        path: PathBuf,
    },

    /// Manage signing keys.
    #[command(subcommand)]
    Key(KeyCommand),

    /// Query the ledger network.
    #[command(subcommand)]
    Network(NetworkCommand),

    /// Write ledger states, the initial blocks a node starts from.
    #[command(subcommand)]
    State(StateCommand),

    /// Inspect transactions.
    #[command(subcommand)]
    Transaction(TransactionCommand),

    /// Interact with UTXOs.
    #[command(subcommand)]
    Utxo(UtxoCommand),
}

#[derive(Debug, Subcommand)]
enum AccountCommand {
    /// Get the balance of an account.
    Balance {
        /// Hex-encoded Ed25519 public key of the account.
        #[arg(value_parser = parse_verifying_key)]
        account: VerifyingKey,
    },
    /// Fund an account with a credit signed by the admin key.
    Fund {
        /// Path to a file containing the hex-encoded Ed25519 admin signing key.
        #[arg(long, value_name = "PATH")]
        key: PathBuf,

        /// Network identifier the envelope is bound to, defaults to the one reported by the ledger.
        #[arg(long)]
        network: Option<String>,

        /// Admin nonce, defaults to the one following the last nonce used by the admin key.
        #[arg(long)]
        nonce: Option<u64>,

        /// Write the signed envelope to a file. Still submits it, unless `--sign-only` is given.
        #[arg(long, value_name = "PATH")]
        output_envelope: Option<PathBuf>,

        /// Only sign the envelope and write it, without submitting it. Requires `--network`,
        /// `--nonce` and `--output-envelope`.
        #[arg(long, requires_all = ["network", "nonce", "output_envelope"])]
        sign_only: bool,

        /// Hex-encoded Ed25519 public key of the account to fund.
        #[arg(value_parser = parse_verifying_key)]
        account: VerifyingKey,

        /// Amount to credit the account with.
        amount: u64,
    },
    /// Get the last nonce used by an account to publish contracts or sign transactions.
    Nonce {
        /// Hex-encoded Ed25519 public key of the account.
        #[arg(value_parser = parse_verifying_key)]
        account: VerifyingKey,
    },
}

#[derive(Debug, Subcommand)]
enum AdminCommand {
    /// Get the last nonce used by the admin key to fund accounts.
    Nonce,
}

#[derive(Debug, Subcommand)]
enum BlockCommand {
    /// Print the hex-encoded envelopes of a ledger block, one per line.
    Get {
        /// Height of the block.
        height: u64,
    },
    /// Get the number of ledger blocks.
    Height,
}

#[derive(Debug, Subcommand)]
#[allow(clippy::large_enum_variant)]
enum ContractCommand {
    /// Sign and publish a contract.
    Publish {
        /// Path to a file containing the hex-encoded Ed25519 signing key.
        #[arg(long, value_name = "PATH")]
        key: PathBuf,

        /// Network identifier the envelope is bound to, defaults to the one reported by the ledger.
        #[arg(long)]
        network: Option<String>,

        /// Publish nonce, defaults to the one following the last nonce used by the key.
        #[arg(long)]
        nonce: Option<u64>,

        /// Write the signed envelope to a file. Still submits it, unless `--sign-only` is given.
        #[arg(long, value_name = "PATH")]
        output_envelope: Option<PathBuf>,

        /// Only sign the envelope and write it, without submitting it. Requires `--network`,
        /// `--nonce` and `--output-envelope`.
        #[arg(long, requires_all = ["network", "nonce", "output_envelope"])]
        sign_only: bool,

        /// Path to the contract.
        wasm: PathBuf,
    },
    /// Interact with contract coordination scripts.
    #[command(subcommand)]
    Script(ScriptCommand),
}

#[derive(Debug, Subcommand)]
enum ScriptCommand {
    /// Call a coordination script exported by a contract, published or `--import`ed, and submit
    /// the resulting transaction, or only write its signed envelope with `--sign-only`.
    Call {
        /// Path to a file containing the hex-encoded Ed25519 signing key.
        #[arg(long, value_name = "PATH")]
        key: PathBuf,

        /// Network identifier the envelope is bound to, defaults to the one reported by the ledger.
        #[arg(long)]
        network: Option<String>,

        /// Transaction nonce, defaults to the one following the last nonce used by the key.
        #[arg(long)]
        nonce: Option<u64>,

        /// Write the signed envelope to a file. Still submits it, unless `--sign-only` is given.
        #[arg(long, value_name = "PATH")]
        output_envelope: Option<PathBuf>,

        /// Only sign the envelope and write it, without submitting it. UTXO inputs and contracts
        /// that are not `--import`ed are still read from the ledger. Requires `--network`,
        /// `--nonce` and `--output-envelope`.
        #[arg(long, requires_all = ["network", "nonce", "output_envelope"])]
        sign_only: bool,

        /// Attach and verify an execution proof. Circuit setup takes about a minute.
        //
        // TODO: cache the circuits?
        #[cfg(feature = "proving")]
        #[arg(long)]
        prove: bool,

        /// Write the encoded transaction to a file. Still submits it, unless `--sign-only` is given.
        #[arg(long, value_name = "PATH")]
        output_transaction: Option<PathBuf>,

        /// Paths to contracts to resolve imports from instead of the ledger.
        #[arg(long = "import", value_name = "PATH")]
        imports: Vec<PathBuf>,

        /// Cardano block height reported to the script (`cardano#block-height`).
        #[arg(long, default_value_t = 0)]
        cardano_block_height: i64,

        /// Cardano current slot reported to the script (`cardano#current-slot`).
        #[arg(long, default_value_t = 0)]
        cardano_current_slot: i64,

        /// Digest of the contract, as base32-lower multibase multihash.
        #[arg(value_parser = parse_digest)]
        digest: [u8; 32],

        /// Script to call.
        script: Box<str>,

        /// Script arguments. UTXO parameters are given as `TRANSACTION:INDEX` input
        /// references, where `TRANSACTION` is a digest as base32-lower multibase multihash.
        /// All other parameters are WAVE-encoded.
        args: Vec<Box<str>>,
    },
}

struct ImportClient<'a, T> {
    imports: HashMap<[u8; 32], Bytes>,
    client: &'a T,
}

impl<T: runtime::Client> runtime::Client for ImportClient<'_, T> {
    async fn get_contract(&self, digest: [u8; 32]) -> anyhow::Result<Bytes> {
        if let Some(wasm) = self.imports.get(&digest) {
            return Ok(wasm.clone());
        }
        self.client.get_contract(digest).await
    }

    async fn get_input_utxo(&self, input: &TransactionInput) -> anyhow::Result<TransactionOutput> {
        self.client.get_input_utxo(input).await
    }
}

#[derive(Debug, Subcommand)]
enum CoroutineCommand {
    /// Print the unspent output at the tip of a coroutine, as `TRANSACTION:INDEX`.
    Tip {
        /// Seed of the coroutine ID, as base32-lower multibase multihash.
        #[arg(value_parser = parse_digest)]
        seed: [u8; 32],

        /// Index of the coroutine ID.
        index: u32,
    },
}

#[derive(Debug, Subcommand)]
enum TokenCommand {
    /// Print the ID of the coroutine holding a token, as `SEED INDEX`.
    Coroutine {
        /// Digest of the transaction that minted the token, as base32-lower multibase
        /// multihash.
        #[arg(value_parser = parse_digest)]
        transaction: [u8; 32],

        /// Mint index of the token in the transaction.
        index: u32,
    },
}

#[derive(Debug, Subcommand)]
enum KeyCommand {
    /// Generate a new Ed25519 key pair.
    Generate,
}

#[derive(Debug, Subcommand)]
enum NetworkCommand {
    /// Get the name of the network the ledger accepts envelopes for.
    Name,
}

#[derive(Debug, Subcommand)]
enum StateCommand {
    /// Write a ledger state holding signed envelopes, in order, as one block.
    Pack {
        /// Path to write the ledger state to.
        #[arg(long, value_name = "PATH")]
        output: PathBuf,

        /// Paths to signed envelopes, as written by `--output-envelope`.
        #[arg(required = true)]
        envelopes: Vec<PathBuf>,
    },
    /// Write a ledger state holding every block of the ledger.
    Export {
        /// Path to write the ledger state to.
        #[arg(long, value_name = "PATH")]
        output: PathBuf,
    },
}

#[derive(Debug, Subcommand)]
enum TransactionCommand {
    /// Get a transaction from the ledger.
    Get {
        /// Digest of the transaction, as base32-lower multibase multihash.
        #[arg(value_parser = parse_digest)]
        digest: [u8; 32],
    },
    /// Print a transaction written by `contract script call --output-transaction`.
    Show {
        /// Path to the encoded transaction.
        path: PathBuf,
    },
}

#[derive(Debug, clap::Args)]
struct UtxoArgs {
    /// Digest of the transaction that produced the UTXO, as base32-lower multibase
    /// multihash.
    #[arg(value_parser = parse_digest)]
    transaction: [u8; 32],

    /// Index of the UTXO in the transaction outputs.
    index: u32,
}

impl From<UtxoArgs> for TransactionInput {
    fn from(UtxoArgs { transaction, index }: UtxoArgs) -> Self {
        Self { transaction, index }
    }
}

#[derive(Debug, Subcommand)]
enum UtxoCommand {
    /// Call a method of a UTXO on the ledger, discarding the resulting state.
    Call {
        #[command(flatten)]
        utxo: UtxoArgs,

        /// Method to call.
        method: Box<str>,

        /// WAVE-encoded method arguments.
        args: Vec<Box<str>>,
    },
    /// Print the WIT of a UTXO's methods, in the shape `utxo call` invokes them.
    Wit {
        #[command(flatten)]
        utxo: UtxoArgs,
    },
}

/// Encode WAVE-encoded `args` as parameters of type `ty`.
fn encode_args(
    ty: &wasm_wave::value::FuncType,
    args: impl IntoIterator<Item = Box<str>>,
) -> anyhow::Result<Bytes> {
    let params_ty = zip(ty.param_names(), ty.params());
    let mut args = args.into_iter();
    let mut buf = BytesMut::new();
    for (name, ty) in params_ty {
        let v = args
            .next()
            .with_context(|| format!("missing value for parameter `{name}`"))?;
        let v = wasm_wave::from_str::<wasm_wave::value::Value>(&ty, &v)
            .with_context(|| format!("failed to parse value for parameter `{name}`"))?;
        wrpc::wave::ValueEncoder::new(ty)
            .encode(&v, &mut buf)
            .with_context(|| format!("failed to encode value of parameter `{name}`"))?;
    }
    ensure!(args.next().is_none(), "trailing arguments");
    Ok(buf.freeze())
}

fn write_results(ty: &wasm_wave::value::FuncType, results: Bytes) -> anyhow::Result<()> {
    if let Some(ty) = wasm_wave::value::Type::tuple(ty.results().collect::<Box<_>>()) {
        let v = wrpc::unpack_with(
            wrpc::wave::ValueDecoder::<wasm_wave::value::Value>::new(ty),
            results,
        )
        .context("failed to decode result tuple")?;
        let s = wasm_wave::to_string(&v).context("failed to encode result tuple")?;
        writeln!(std::io::stdout(), "{s}")
    } else {
        ensure!(results.is_empty(), "unexpected result data");
        writeln!(std::io::stdout(), "()")
    }
    .context("failed to write result tuple to stdout")
}

fn read_signing_key(path: &Path) -> anyhow::Result<SigningKey> {
    let key = fs::read_to_string(path)
        .with_context(|| format!("failed to read signing key from `{}`", path.display()))?;
    let key = Zeroizing::new(key);
    let mut buf = Zeroizing::new([0u8; 32]);
    hex::decode_to_slice(key.trim(), &mut *buf).context("key hex is not valid")?;
    Ok(SigningKey::from_bytes(&buf))
}

fn parse_input(s: &str) -> anyhow::Result<TransactionInput> {
    let (transaction, index) = s
        .rsplit_once(':')
        .context("input must be formatted as `TRANSACTION:INDEX`")?;
    let index = index.parse().context("input index is not valid")?;
    let transaction = parse_digest(transaction).context("transaction digest is not valid")?;
    Ok(TransactionInput::new(transaction, index))
}

fn parse_verifying_key(s: &str) -> anyhow::Result<VerifyingKey> {
    let mut buf = [0u8; 32];
    hex::decode_to_slice(s, &mut buf).context("key hex is not valid")?;
    let key = VerifyingKey::from_bytes(&buf)?;
    Ok(key)
}

async fn exec<T>(command: Command, client: &Client<T>) -> anyhow::Result<()>
where
    T: Transport,
    wrpc::http::Client<T::Wrpc>: Invoke,
{
    match command {
        Command::Account(AccountCommand::Balance { account }) => {
            let balance = client.get_account_balance(&account).await?;
            let balance = balance.with_context(|| {
                format!("account `{}` not found", hex::encode(account.as_bytes()))
            })?;
            writeln!(std::io::stdout(), "{balance}").context("failed to write balance to stdout")
        }
        Command::Account(AccountCommand::Fund {
            key,
            network,
            nonce,
            output_envelope,
            sign_only,
            account,
            amount,
        }) => {
            let key = read_signing_key(&key)?;
            let (network, nonce) = try_join!(client.resolve_network(network), async {
                match nonce {
                    Some(nonce) => Ok(nonce),
                    None => client.next_admin_nonce().await,
                }
            })?;
            let fund = Fund {
                nonce,
                account: account.to_bytes(),
                amount,
            };
            let envelope = build_fund_envelope(key, network, fund)?;
            if let Some(path) = output_envelope {
                fs::write(&path, &envelope)
                    .with_context(|| format!("failed to write `{}`", path.display()))?;
            }
            if sign_only {
                Ok(())
            } else {
                client.submit_fund_envelope(envelope).await
            }
        }
        Command::Account(AccountCommand::Nonce { account }) => {
            let nonce = client.get_account_nonce(&account).await?;
            let nonce = nonce.with_context(|| {
                format!("account `{}` not found", hex::encode(account.as_bytes()))
            })?;
            writeln!(std::io::stdout(), "{nonce}").context("failed to write nonce to stdout")
        }
        Command::Admin(AdminCommand::Nonce) => {
            let nonce = client.get_admin_nonce().await?;
            writeln!(std::io::stdout(), "{nonce}").context("failed to write nonce to stdout")
        }
        Command::Block(BlockCommand::Get { height }) => {
            let envelopes = client.get_block(height).await?;
            let envelopes = envelopes.with_context(|| format!("block {height} not found"))?;
            let mut stdout = std::io::stdout().lock();
            for envelope in envelopes {
                writeln!(stdout, "{}", hex::encode(envelope))
                    .context("failed to write envelopes to stdout")?;
            }
            Ok(())
        }
        Command::Block(BlockCommand::Height) => {
            let height = client.block_height().await?;
            writeln!(std::io::stdout(), "{height}").context("failed to write height to stdout")
        }
        Command::Digest { path } => {
            let buf =
                fs::read(&path).with_context(|| format!("failed to read `{}`", path.display()))?;
            let digest = Sha256::digest(&buf);
            writeln!(std::io::stdout(), "{}", encode_digest(&digest.into()))
                .context("failed to write digest to stdout")
        }
        Command::Contract(ContractCommand::Publish {
            key,
            network,
            nonce,
            output_envelope,
            sign_only,
            wasm,
        }) => {
            let key = read_signing_key(&key)?;
            let wasm =
                fs::read(&wasm).with_context(|| format!("failed to read `{}`", wasm.display()))?;
            let (network, nonce) = try_join!(client.resolve_network(network), async {
                match nonce {
                    Some(nonce) => Ok(nonce),
                    None => client.next_account_nonce(&key.verifying_key()).await,
                }
            })?;
            let publish = Publish {
                nonce,
                wasm: wasm.as_slice().into(),
            };
            let envelope = build_publish_envelope(key, network, publish)?;
            if let Some(path) = output_envelope {
                fs::write(&path, &envelope)
                    .with_context(|| format!("failed to write `{}`", path.display()))?;
            }
            let digest = if sign_only {
                Sha256::digest(&wasm).into()
            } else {
                client.submit_publish_envelope(envelope).await?
            };
            writeln!(std::io::stdout(), "{}", encode_digest(&digest))
                .context("failed to write digest to stdout")
        }
        Command::Contract(ContractCommand::Script(ScriptCommand::Call {
            key,
            network,
            nonce,
            output_envelope,
            sign_only,
            #[cfg(feature = "proving")]
            prove,
            output_transaction,
            imports,
            cardano_block_height,
            cardano_current_slot,
            digest,
            script,
            args,
        })) => {
            let key = read_signing_key(&key)?;
            let mut imported = HashMap::with_capacity(imports.len());
            for path in imports {
                let wasm = fs::read(&path)
                    .with_context(|| format!("failed to read `{}`", path.display()))?;
                imported.insert(Sha256::digest(&wasm).into(), Bytes::from(wasm));
            }
            let imports = ImportClient {
                imports: imported,
                client,
            };
            let mut contracts = HashMap::default();
            let wasm = imports.get_contract(digest).await?;
            let contract = compile_contract(
                &imports,
                client.engine(),
                client.wizer(),
                &wasm,
                &digest,
                &mut contracts,
            )
            .await?;

            let script = contract.get_coordination_script(&script)?;
            ensure!(
                script
                    .results()
                    .iter()
                    .all(|ty| *ty == ScriptValueType::Utxo || !ty.has_handles()),
                "token results and results with nested UTXOs or tokens are not supported"
            );

            let ty = script.ty();
            let params_ty = ty.params();
            let mut params = Vec::with_capacity(params_ty.len());
            let mut args = args.into_iter();
            for ((name, ty), script_ty) in zip(params_ty, script.params()) {
                let v = args
                    .next()
                    .with_context(|| format!("missing value for parameter `{name}`"))?;
                let v = v.as_ref();
                let v = match script_ty {
                    ScriptValueType::Utxo => {
                        let utxo = parse_input(v).with_context(|| {
                            format!("failed to parse UTXO input for parameter `{name}`")
                        })?;
                        utxo.into()
                    }
                    ScriptValueType::Token => bail!("token parameter `{name}` is not supported"),
                    script_ty if script_ty.has_handles() => {
                        bail!("parameter `{name}` with nested UTXOs or tokens is not supported")
                    }
                    _ => {
                        let v = wasm_wave::from_str::<Val>(&ty, v).with_context(|| {
                            format!("failed to parse value for parameter `{name}`")
                        })?;
                        v.into()
                    }
                };
                params.push(v);
            }
            ensure!(args.next().is_none(), "trailing arguments");
            let mut results = vec![Val::Bool(false); ty.results().len()];

            let account = key.verifying_key();
            let (network, nonce) = try_join!(client.resolve_network(network), async {
                match nonce {
                    Some(nonce) => Ok(nonce),
                    None => {
                        let nonce = client.get_account_nonce(&account).await?;
                        let nonce = nonce.unwrap_or_default();
                        nonce.checked_add(1).context("account nonce exhausted")
                    }
                }
            })?;
            let mut utxos = Vec::default();
            let ctx = Ctx {
                cardano: CardanoCtx {
                    block_height: cardano_block_height,
                    current_slot: cardano_current_slot,
                },
                ..Ctx::default()
            };
            let mut store = Store::new(client.engine(), ctx);
            #[cfg(target_os = "wasi")]
            store.set_fuel(wasi::FUEL)?;
            #[cfg(feature = "proving")]
            let mut prover = proving::prover(prove);
            #[cfg(not(feature = "proving"))]
            let mut prover = None;
            let (tx, execution) = call_coordination_script(
                &mut store,
                &imports,
                client.wizer(),
                &contract,
                &wasm,
                &script,
                &mut contracts,
                params,
                BTreeMap::from([(account.to_bytes(), nonce)]),
                &mut results,
                &mut utxos,
                prover.as_mut(),
            )
            .await?;
            #[cfg(feature = "proving")]
            let execution = proving::verify(
                prover,
                execution,
                &tx,
                &imports,
                client.engine(),
                client.wizer(),
            )
            .await?;
            if let Err(err) = execution {
                warn!(?err, "failed to check execution trace");
            }
            resolve_utxo_results(&mut store, &utxos, zip(&mut results, script.results()))?;
            let results = wasm_wave::to_string(&Val::Tuple(results))
                .context("failed to encode result tuple")?;
            if let Some(path) = output_transaction {
                let tx = minicbor::to_vec(&tx).context("failed to encode transaction")?;
                fs::write(&path, &tx)
                    .with_context(|| format!("failed to write `{}`", path.display()))?;
            }
            let signed = sign_only
                .then(|| tx.digest())
                .transpose()
                .context("failed to encode transaction")?;
            let envelope = build_transaction_envelope(key, network, tx)?;
            if let Some(path) = output_envelope {
                fs::write(&path, &envelope)
                    .with_context(|| format!("failed to write `{}`", path.display()))?;
            }
            if let Some(digest) = signed {
                info!(digest = %encode_digest(&digest), "wrote transaction envelope");
            } else {
                let digest = client.submit_transaction_envelope(envelope).await?;
                info!(digest = %encode_digest(&digest), "submitted transaction");
            }
            writeln!(std::io::stdout(), "{results}")
                .context("failed to write result tuple to stdout")
        }
        Command::Coroutine(CoroutineCommand::Tip { seed, index }) => {
            let Some(TransactionInput { transaction, index }) = client
                .get_coroutine_tip(CoroutineId { seed, index })
                .await?
            else {
                bail!("coroutine not found")
            };
            let transaction = encode_digest(&transaction);
            writeln!(std::io::stdout(), "{transaction}:{index}")
                .context("failed to write coroutine tip to stdout")
        }
        Command::Token(TokenCommand::Coroutine { transaction, index }) => {
            let id = TokenId { transaction, index };
            let Some(CoroutineId { seed, index }) = client.get_token_coroutine(&id).await? else {
                bail!("token not found")
            };
            let seed = encode_digest(&seed);
            writeln!(std::io::stdout(), "{seed} {index}")
                .context("failed to write token coroutine to stdout")
        }
        Command::Key(KeyCommand::Generate) => {
            let key = SigningKey::generate(&mut OsRng);
            info!(
                public_key = hex::encode(key.verifying_key().to_bytes()),
                "generated key pair"
            );
            writeln!(std::io::stdout(), "{}", hex::encode(key.to_bytes()))
                .context("failed to write signing key to stdout")
        }
        Command::Network(NetworkCommand::Name) => {
            let name = client.get_network().await?;
            writeln!(std::io::stdout(), "{name}").context("failed to write network name to stdout")
        }
        Command::State(StateCommand::Pack { output, envelopes }) => {
            let mut block = Vec::with_capacity(envelopes.len());
            for path in envelopes {
                let envelope = fs::read(&path)
                    .with_context(|| format!("failed to read `{}`", path.display()))?;
                read_envelope(&envelope)
                    .with_context(|| format!("`{}` is not a valid envelope", path.display()))?;
                block.push(Bytes::from(envelope));
            }
            let state = encode_state(&[block]).context("failed to encode ledger state")?;
            fs::write(&output, state)
                .with_context(|| format!("failed to write `{}`", output.display()))
        }
        Command::State(StateCommand::Export { output }) => {
            let height = client.block_height().await?;
            let mut state = Vec::default();
            for height in 0..height {
                let envelopes = client.get_block(height).await?;
                let envelopes = envelopes.with_context(|| format!("block {height} not found"))?;
                state.push(envelopes);
            }
            let state = encode_state(&state).context("failed to encode ledger state")?;
            fs::write(&output, state)
                .with_context(|| format!("failed to write `{}`", output.display()))
        }
        Command::Transaction(TransactionCommand::Get { digest }) => {
            let tx = client.get_transaction(digest).await?;
            let tx = tx.context("transaction not found")?;
            let tx = toml::to_string_pretty(&tx).context("failed to encode TOML")?;
            write!(std::io::stdout(), "{tx}").context("failed to write transaction to stdout")
        }
        Command::Transaction(TransactionCommand::Show { path }) => {
            let buf =
                fs::read(&path).with_context(|| format!("failed to read `{}`", path.display()))?;
            let tx: Transaction = minicbor::decode(&buf).context("failed to decode transaction")?;
            let tx = toml::to_string_pretty(&tx).context("failed to encode TOML")?;
            write!(std::io::stdout(), "{tx}").context("failed to write transaction to stdout")
        }
        Command::Utxo(UtxoCommand::Call { utxo, method, args }) => {
            let input = TransactionInput::from(utxo);
            let wasm = client.get_utxo_wit(&input, Some(APPLICATION_WASM)).await?;
            let wasm = wit_parser::decoding::decode(&wasm).context("failed to decode UTXO WIT")?;
            let wit_parser::decoding::DecodedWasm::WitPackage(resolve, pkg) = wasm else {
                bail!("UTXO WIT is not a WIT package")
            };
            let utxo = resolve.packages[pkg]
                .interfaces
                .get("utxo")
                .context("`utxo` interface not found")?;
            let ty = resolve.interfaces[*utxo]
                .functions
                .get(&*method)
                .with_context(|| format!("method `{method}` not found"))?;
            let ty = wasm_wave::value::resolve_wit_func_type(&resolve, ty)
                .context("failed to resolve method type")?;
            let args = encode_args(&ty, args)?;
            let rx = client.call_utxo_method(&input, &method, &args).await?;
            write_results(&ty, rx)
        }
        Command::Utxo(UtxoCommand::Wit { utxo }) => {
            let input = TransactionInput::from(utxo);
            let wit = client.get_utxo_wit(&input, None).await?;
            std::io::stdout()
                .write_all(&wit)
                .context("failed to write WIT to stdout")
        }
    }
}
