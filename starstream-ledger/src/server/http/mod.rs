use core::error::Error;
use core::iter::zip;
use core::sync::atomic::Ordering;

use std::collections::{HashMap, HashSet, hash_map};
use std::sync::Arc;

use bytes::{Buf, Bytes, BytesMut};
use ed25519_dalek::VerifyingKey;
use futures::TryFutureExt as _;
use http::HeaderValue;
use http::header::{
    ACCEPT, ACCESS_CONTROL_ALLOW_HEADERS, ACCESS_CONTROL_ALLOW_METHODS,
    ACCESS_CONTROL_ALLOW_ORIGIN, ACCESS_CONTROL_EXPOSE_HEADERS, ACCESS_CONTROL_MAX_AGE, ALLOW,
    CONTENT_LENGTH, CONTENT_TYPE, LOCATION, VARY, X_CONTENT_TYPE_OPTIONS,
};
use http_body_util::BodyExt;
use mediatype::MediaType;
use sha2::{Digest as _, Sha256};
use starstream_runtime::UtxoContext;
use tokio::sync::TryAcquireError;
use wasmparser::WasmFeatures;
use wasmtime::component::{ResourceTable, Type, Val};
use wrpc::wasmtime::{TupleDecoder, TupleEncoder};
use wrpc::{Codec, Decode, Header, RawCodec};

use crate::cose::read_envelope;
use crate::runtime::apply_state;
use crate::server::wit::{self, ComponentExports};
use crate::server::{Contract, Ctx, Ledger, OutputRef, TokenRef, Transaction, UtxoCtx};
use crate::wrpc::bindings;
use crate::wrpc::bindings::starstream::ledger::types::GetError;
use crate::wrpc::unpack_val;
use crate::wrpc::{
    LEDGER_ACCOUNT_INSTANCE, LEDGER_ADMIN_INSTANCE, LEDGER_BLOCK_INSTANCE,
    LEDGER_CONTRACT_INSTANCE, LEDGER_COROUTINE_INSTANCE, LEDGER_NETWORK_INSTANCE,
    LEDGER_TOKEN_INSTANCE, LEDGER_TRANSACTION_INSTANCE, LEDGER_UTXO_INSTANCE,
};
use crate::{
    APPLICATION_COSE, APPLICATION_WASM, APPLICATION_WRPC, Action, Block, CoroutineId, Fund,
    Message, Publish, TokenOrigin, TransactionInput, TransactionOutput, coroutine_seed,
    encode_digest, parse_digest,
};

mod accept;
#[cfg(feature = "tcp")]
mod tcp;

mod error;
use error::*;

const MAX_ENVELOPE_SIZE: usize = 1 << 24;

const TEXT_PLAIN_UTF_8: MediaType = MediaType::from_parts(
    mediatype::names::TEXT,
    mediatype::names::PLAIN,
    None,
    &[(mediatype::names::CHARSET, mediatype::values::UTF_8)],
);

/// Build a `text/plain` response with status `code` and `body`.
pub fn build_text_response<T>(
    code: http::StatusCode,
    body: impl Into<T>,
) -> http::Result<http::Response<http_body_util::Full<T>>>
where
    T: Buf + Sync + Send + 'static,
{
    http::Response::builder()
        .status(code)
        .header(CONTENT_TYPE, TEXT_PLAIN_UTF_8.to_string())
        .header(X_CONTENT_TYPE_OPTIONS, "nosniff")
        .body(http_body_util::Full::new(body.into()))
}

fn build_options_or_method_not_allowed(
    allow: &'static str,
    method: &http::Method,
    path: &str,
) -> http::Result<http::Response<http_body_util::Full<Bytes>>> {
    let res = http::Response::builder().header(ALLOW, allow);
    if method == http::Method::OPTIONS {
        res.header(ACCESS_CONTROL_ALLOW_METHODS, allow)
            .header(ACCESS_CONTROL_ALLOW_HEADERS, "*")
            .header(ACCESS_CONTROL_MAX_AGE, "86400")
            .body(http_body_util::Full::default())
    } else {
        res.status(http::StatusCode::METHOD_NOT_ALLOWED)
            .header(CONTENT_TYPE, TEXT_PLAIN_UTF_8.to_string())
            .header(X_CONTENT_TYPE_OPTIONS, "nosniff")
            .body(http_body_util::Full::new(
                format!("method `{method}` not allowed for path `{path}`").into(),
            ))
    }
}

/// Parse the UTXO reference of a `transaction=DIGEST&index=INDEX` query,
/// `None` for an empty one.
fn parse_utxo_query(query: Option<&str>) -> Result<Option<([u8; 32], usize)>, UtxoQueryError> {
    let mut transaction = None;
    let mut index = None;
    for (name, value) in form_urlencoded::parse(query.unwrap_or_default().as_bytes()) {
        match &*name {
            "transaction" if transaction.is_some() => {
                return Err(UtxoQueryError::DuplicateParameter(name.into()));
            }
            "transaction" => {
                let digest =
                    parse_digest(&value).map_err(UtxoQueryError::TransactionDigestParsing)?;
                transaction = Some(digest);
            }
            "index" if index.is_some() => {
                return Err(UtxoQueryError::DuplicateParameter(name.into()));
            }
            "index" => {
                let i: u32 = value.parse().map_err(UtxoQueryError::IndexParsing)?;
                let i = usize::try_from(i).map_err(|_| UtxoQueryError::IndexOverflow)?;
                index = Some(i);
            }
            name => return Err(UtxoQueryError::UnknownParameter(name.into())),
        }
    }
    match (transaction, index) {
        (Some(transaction), Some(index)) => Ok(Some((transaction, index))),
        (None, None) => Ok(None),
        (None, Some(..)) => Err(UtxoQueryError::TransactionMissing),
        (Some(..), None) => Err(UtxoQueryError::IndexMissing),
    }
}

fn allow_cross_origin<T>(mut res: http::Response<T>) -> http::Response<T> {
    let headers = res.headers_mut();
    headers.insert(ACCESS_CONTROL_ALLOW_ORIGIN, HeaderValue::from_static("*"));
    headers.insert(ACCESS_CONTROL_EXPOSE_HEADERS, HeaderValue::from_static("*"));
    res
}

impl Ledger {
    async fn handle_contract_get<const HEAD: bool>(
        &self,
        headers: http::HeaderMap,
        digest: &str,
    ) -> Result<http::Response<http_body_util::Full<Bytes>>, ContractGetError> {
        const AVAILABLE_TYPES: &[MediaType] = &[APPLICATION_COSE, APPLICATION_WASM];

        let digest = parse_digest(digest).map_err(ContractGetError::DigestParsing)?;

        let accept =
            accept::negotiate(&headers, AVAILABLE_TYPES).map_err(ContractGetError::AcceptHeader)?;

        let contracts = self.contracts.read().await;
        let contract = contracts
            .get(&digest)
            .ok_or(ContractGetError::ContractNotFound)?;

        let res = http::Response::builder()
            .header(VARY, ACCEPT.as_str())
            .header(X_CONTENT_TYPE_OPTIONS, "nosniff");
        if accept == &APPLICATION_WASM {
            res.header(CONTENT_TYPE, APPLICATION_WASM.to_string())
                .header(CONTENT_LENGTH, contract.wasm.len())
                .body(if HEAD {
                    http_body_util::Full::default()
                } else {
                    http_body_util::Full::new(contract.wasm.clone())
                })
        } else {
            res.header(CONTENT_TYPE, APPLICATION_COSE.to_string())
                .header(CONTENT_LENGTH, contract.envelope.len())
                .body(if HEAD {
                    http_body_util::Full::default()
                } else {
                    http_body_util::Full::new(contract.envelope.clone())
                })
        }
        .map_err(ContractGetError::Http)
    }

    async fn handle_publish_post(
        &self,
        envelope: Bytes,
        signers: Vec<VerifyingKey>,
        Publish { nonce, wasm }: Publish,
    ) -> Result<http::Response<http_body_util::Full<Bytes>>, PublishPostError> {
        let [account] = signers[..] else {
            return Err(PublishPostError::SignerCount(signers.len()));
        };
        let types = wasmparser::Validator::new_with_features(
            WasmFeatures::default() | WasmFeatures::CM_IMPLEMENTS,
        )
        .validate_all(&wasm)
        .map_err(PublishPostError::Wasm)?;
        let ComponentExports { utxo_wits, scripts } =
            wit::component_exports(&wasm, &types).map_err(PublishPostError::Wit)?;

        let digest: [u8; 32] = Sha256::digest(&wasm).into();
        if !self.allow_unprovable {
            starstream_proving_runtime::check_component(&wasm, &scripts, &digest)
                .map_err(PublishPostError::UnsupportedContract)?;
        }
        let mut contracts = self.contracts.write().await;
        let hash_map::Entry::Vacant(entry) = contracts.entry(digest) else {
            return Err(PublishPostError::AlreadyExists(digest));
        };
        let mut blocks = {
            let accounts = self.accounts.read().await;
            let Some(account) = accounts.get(&account) else {
                return Err(PublishPostError::AccountNotFound(account.to_bytes()));
            };
            let blocks = self.blocks.write().await;
            let last_nonce = account.last_nonce.load(Ordering::Relaxed);
            if nonce <= last_nonce {
                return Err(PublishPostError::NonceTooLow { last_nonce, nonce });
            }
            let required = envelope.len() as _;
            if let Err(available) =
                account
                    .balance
                    .try_update(Ordering::Relaxed, Ordering::Relaxed, |balance| {
                        balance.checked_sub(required)
                    })
            {
                return Err(PublishPostError::InsufficientBalance {
                    required,
                    available,
                });
            }
            account.last_nonce.store(nonce, Ordering::Relaxed);
            blocks
        };
        // TODO: Split component
        entry.insert(Arc::new(Contract {
            utxo_wits,
            wasm: wasm.into(),
            envelope: envelope.clone(),
        }));
        blocks.push(Block {
            actions: Box::from([Action::UploadContract(envelope)]),
        });
        let digest = encode_digest(&digest);
        http::Response::builder()
            .status(http::StatusCode::CREATED)
            .header(CONTENT_TYPE, TEXT_PLAIN_UTF_8.to_string())
            .header(X_CONTENT_TYPE_OPTIONS, "nosniff")
            .header(LOCATION, format!("/contracts/{digest}"))
            .body(http_body_util::Full::new(digest.into()))
            .map_err(PublishPostError::Http)
    }

    async fn handle_fund_post(
        &self,
        envelope: Bytes,
        signers: Vec<VerifyingKey>,
        Fund {
            nonce,
            account,
            amount,
        }: Fund,
    ) -> Result<http::Response<http_body_util::Full<Bytes>>, FundPostError> {
        let [key] = signers[..] else {
            return Err(FundPostError::SignerCount(signers.len()));
        };
        let account = VerifyingKey::from_bytes(&account).map_err(FundPostError::Key)?;
        if account.is_weak() {
            return Err(FundPostError::WeakKey);
        }

        if key != self.admin.key {
            return Err(FundPostError::NotAdmin(key.to_bytes()));
        }
        let mut accounts = self.accounts.write().await;
        let mut blocks = self.blocks.write().await;
        let last_nonce = self.admin.last_nonce.load(Ordering::Relaxed);
        if nonce <= last_nonce {
            return Err(FundPostError::NonceTooLow { last_nonce, nonce });
        }
        self.admin.last_nonce.store(nonce, Ordering::Relaxed);
        let account = accounts.entry(account).or_default();
        account
            .balance
            .update(Ordering::Relaxed, Ordering::Relaxed, |balance| {
                balance.saturating_add(amount)
            });
        blocks.push(Block {
            actions: Box::from([Action::FundAccount(envelope)]),
        });
        build_text_response(http::StatusCode::OK, "").map_err(FundPostError::Http)
    }

    async fn handle_transaction_get<const HEAD: bool>(
        &self,
        headers: http::HeaderMap,
        digest: &str,
    ) -> Result<http::Response<http_body_util::Full<Bytes>>, TransactionGetError> {
        const AVAILABLE_TYPES: &[MediaType] = &[APPLICATION_COSE];

        let digest = parse_digest(digest).map_err(TransactionGetError::DigestParsing)?;

        accept::negotiate(&headers, AVAILABLE_TYPES).map_err(TransactionGetError::AcceptHeader)?;

        let txs = self.transactions.read().await;
        let tx = txs
            .get(&digest)
            .ok_or(TransactionGetError::TransactionNotFound)?;

        http::Response::builder()
            .header(VARY, ACCEPT.as_str())
            .header(CONTENT_TYPE, APPLICATION_COSE.to_string())
            .header(CONTENT_LENGTH, tx.envelope.len())
            .header(X_CONTENT_TYPE_OPTIONS, "nosniff")
            .body(if HEAD {
                http_body_util::Full::default()
            } else {
                http_body_util::Full::new(tx.envelope.clone())
            })
            .map_err(TransactionGetError::Http)
    }

    async fn handle_transaction_post(
        &self,
        envelope: Bytes,
        signers: Vec<VerifyingKey>,
        transaction: crate::Transaction,
    ) -> Result<http::Response<http_body_util::Full<Bytes>>, TransactionPostError> {
        let digest = transaction
            .digest()
            .map_err(TransactionPostError::CborEncoding)?;
        let crate::Transaction {
            inputs,
            outputs,
            nonces,
            ..
        } = &transaction;
        // TODO: Once required signers carry full keys, check each against the envelope signers.
        if !transaction.required_signers.is_empty() {
            return Err(TransactionPostError::InputUnauthorized);
        }
        let mut signer_nonces = Vec::with_capacity(nonces.len());
        for (key, nonce) in nonces {
            let Some(signer) = signers.iter().find(|signer| signer.as_bytes() == key) else {
                return Err(TransactionPostError::NonceUnsigned(*key));
            };
            signer_nonces.push((*signer, *nonce));
        }
        for signer in &signers {
            if !nonces.contains_key(signer.as_bytes()) {
                return Err(TransactionPostError::NonceMissing(signer.to_bytes()));
            }
        }
        let mut resolved_inputs = Vec::with_capacity(inputs.len());
        let mut unique_inputs = HashSet::with_capacity(inputs.len());
        for TransactionInput { transaction, index } in inputs {
            let index =
                usize::try_from(*index).map_err(|_| TransactionPostError::InputIndexOverflow)?;
            if !unique_inputs.insert((*transaction, index)) {
                return Err(TransactionPostError::InputDuplicate);
            }
            resolved_inputs.push((*transaction, index));
        }
        let mut continued_inputs = HashSet::with_capacity(outputs.len());
        for output in outputs {
            if let Some(input) = output.input
                && !continued_inputs.insert(input)
            {
                return Err(TransactionPostError::OutputInputDuplicate(input));
            }
        }
        let seed = coroutine_seed(nonces);
        let mut created = HashSet::with_capacity(outputs.len());
        for (index, output) in (0..).zip(outputs) {
            if output.input.is_some() {
                continue;
            }
            if output.coroutine.seed != seed || !created.insert(output.coroutine.index) {
                return Err(TransactionPostError::OutputCoroutineInvalid(index));
            }
        }
        let mut minted: HashSet<_> = HashSet::default();
        let mut output_token_ids = Vec::with_capacity(outputs.len());
        for output in outputs {
            let mut token_ids = Vec::with_capacity(output.tokens.len());
            for token in &output.tokens {
                let id = match &token.origin {
                    TokenOrigin::Minted(index) => {
                        if !minted.insert(*index) {
                            return Err(TransactionPostError::TokenMintDuplicate(*index));
                        }
                        TokenRef {
                            transaction: digest,
                            index: *index,
                        }
                    }
                    TokenOrigin::Carried(id) => TokenRef {
                        transaction: id.transaction,
                        index: id.index,
                    },
                };
                token_ids.push(id);
            }
            output_token_ids.push(token_ids);
        }
        let transaction = bindings::starstream::ledger::types::Transaction::from(transaction);
        let mut encoded = BytesMut::new();
        wrpc::pack((Ok::<_, GetError>(&transaction),), &mut encoded)
            .map_err(TransactionPostError::WrpcEncoding)?;

        let mut txs = self.transactions.write().await;
        if txs.contains_key(&digest) {
            return Err(TransactionPostError::AlreadyExists(digest));
        }
        let mut accounts = self.accounts.write().await;
        let mut coroutines = self.coroutines.write().await;
        let mut tokens = self.tokens.write().await;
        let mut blocks = self.blocks.write().await;
        for &(key, nonce) in &signer_nonces {
            let last_nonce = accounts
                .get(&key)
                .map_or(0, |account| account.last_nonce.load(Ordering::Relaxed));
            if nonce <= last_nonce {
                return Err(TransactionPostError::NonceTooLow {
                    key: key.to_bytes(),
                    last_nonce,
                    nonce,
                });
            }
        }
        let mut spent_outputs = Vec::with_capacity(resolved_inputs.len());
        for (tx, i) in &resolved_inputs {
            // TODO: Verify transaction signatures
            let Transaction { outputs, .. } =
                txs.get(tx).ok_or(TransactionPostError::InputNotFound)?;
            let utxo = outputs.get(*i).ok_or(TransactionPostError::InputNotFound)?;
            let utxo = utxo.as_ref().ok_or(TransactionPostError::InputNotFound)?;
            spent_outputs.push(utxo.clone());
        }
        for output in &transaction.outputs {
            let Some(input) = output.input else {
                continue;
            };
            let Some(spent) = usize::try_from(input)
                .ok()
                .and_then(|input| spent_outputs.get(input))
            else {
                return Err(TransactionPostError::OutputInputNotFound(input));
            };
            if output.contract != spent.contract
                || *output.instance != *spent.instance
                || output.coroutine.seed != spent.coroutine.seed
                || output.coroutine.index != spent.coroutine.index
            {
                return Err(TransactionPostError::OutputCoroutineMismatch(input));
            }
        }
        let mut spent_tokens: HashMap<_, _> = HashMap::default();
        for ((input, spent), (tx, ..)) in zip(zip(0.., &spent_outputs), &resolved_inputs) {
            for token in &spent.tokens {
                let id = match &token.origin {
                    TokenOrigin::Minted(index) => TokenRef {
                        transaction: *tx,
                        index: *index,
                    },
                    TokenOrigin::Carried(id) => TokenRef {
                        transaction: id.transaction,
                        index: id.index,
                    },
                };
                spent_tokens.insert(id, (input, token));
            }
        }
        for (output, ids) in zip(&transaction.outputs, &output_token_ids) {
            for (token, id) in zip(&output.tokens, ids) {
                let bindings::starstream::ledger::types::TokenOrigin::Carried(token_id) =
                    &token.origin
                else {
                    continue;
                };
                let Some((.., spent)) = spent_tokens.remove(id) else {
                    return Err(TransactionPostError::TokenUnavailable((*token_id).into()));
                };
                if token.contract != spent.contract || *token.instance != *spent.instance {
                    return Err(TransactionPostError::TokenMismatch((*token_id).into()));
                }
            }
        }
        if let Some((input, ..)) = spent_tokens.into_values().min_by_key(|(input, ..)| *input) {
            return Err(TransactionPostError::InputTokensDropped(input));
        }
        // TODO: Verify sum(inputs) >= sum(outputs) + fee
        for (key, nonce) in signer_nonces {
            let account = accounts.entry(key).or_default();
            account.last_nonce.store(nonce, Ordering::Relaxed);
        }
        for (tx, i) in resolved_inputs {
            let Some(Transaction { outputs, .. }) = txs.get_mut(&tx) else {
                unreachable!();
            };
            outputs[i] = None;
        }
        for spent in &spent_outputs {
            coroutines.remove(&spent.coroutine);
        }
        let outputs = (0..)
            .zip(transaction.outputs)
            .zip(output_token_ids)
            .map(|((index, output), ids)| {
                let output = TransactionOutput::from(output);
                let tip = OutputRef {
                    transaction: digest,
                    index,
                };
                coroutines.insert(output.coroutine, tip);
                for id in ids {
                    tokens.insert(id, output.coroutine);
                }
                Some(Arc::new(output))
            })
            .collect();
        let tx = Transaction {
            outputs,
            envelope: envelope.clone(),
            encoded: encoded.freeze(),
        };
        txs.insert(digest, tx);
        blocks.push(Block {
            actions: Box::from([Action::Transaction(envelope)]),
        });
        let digest = encode_digest(&digest);
        http::Response::builder()
            .status(http::StatusCode::CREATED)
            .header(CONTENT_TYPE, TEXT_PLAIN_UTF_8.to_string())
            .header(X_CONTENT_TYPE_OPTIONS, "nosniff")
            .header(LOCATION, format!("/transactions/{digest}"))
            .body(http_body_util::Full::new(digest.into()))
            .map_err(TransactionPostError::Http)
    }

    async fn handle_envelope_post<T>(
        &self,
        body: T,
    ) -> Result<http::Response<http_body_util::Full<Bytes>>, EnvelopePostError>
    where
        T: http_body::Body<Data = Bytes>,
        T::Error: Into<Box<dyn Error + Send + Sync>>,
    {
        if body.size_hint().lower() > MAX_ENVELOPE_SIZE as u64 {
            return Err(EnvelopePostError::BodyTooLarge(MAX_ENVELOPE_SIZE));
        }
        let body = http_body_util::Limited::new(body, MAX_ENVELOPE_SIZE)
            .collect()
            .await
            .map_err(|err| {
                if err.is::<http_body_util::LengthLimitError>() {
                    EnvelopePostError::BodyTooLarge(MAX_ENVELOPE_SIZE)
                } else if err
                    .downcast_ref::<std::io::Error>()
                    .is_some_and(|err| err.kind() == std::io::ErrorKind::TimedOut)
                {
                    EnvelopePostError::BodyTimeout
                } else {
                    EnvelopePostError::Body(err)
                }
            })?;
        self.admit_envelope(body.to_bytes()).await
    }

    /// Admit the envelope `body`, appending it to the ledger as a new block.
    pub(super) async fn admit_envelope(
        &self,
        body: Bytes,
    ) -> Result<http::Response<http_body_util::Full<Bytes>>, EnvelopePostError> {
        if body.len() > MAX_ENVELOPE_SIZE {
            return Err(EnvelopePostError::BodyTooLarge(MAX_ENVELOPE_SIZE));
        }
        let (signers, envelope) = read_envelope(&body).map_err(EnvelopePostError::Envelope)?;
        if *envelope.network != *self.network {
            return Err(EnvelopePostError::Network {
                got: envelope.network,
                expected: Arc::clone(&self.network),
            });
        }
        match envelope.message {
            Message::Fund(fund) => self
                .handle_fund_post(body, signers, fund)
                .await
                .map_err(EnvelopePostError::Fund),
            Message::Publish(publish) => self
                .handle_publish_post(body, signers, publish)
                .await
                .map_err(EnvelopePostError::Publish),
            Message::Transaction(tx) => self
                .handle_transaction_post(body, signers, tx)
                .await
                .map_err(EnvelopePostError::Transaction),
        }
    }

    async fn get_utxo(
        &self,
        transaction: [u8; 32],
        index: usize,
    ) -> Option<Arc<TransactionOutput>> {
        let txs = self.transactions.read().await;
        let Transaction { outputs, .. } = txs.get(&transaction)?;
        let utxo = outputs.get(index)?;
        utxo.clone()
    }

    async fn handle_rpc_get<const HEAD: bool>(
        &self,
        headers: http::HeaderMap,
        query: Option<&str>,
    ) -> Result<http::Response<http_body_util::Full<Bytes>>, RpcGetError> {
        const AVAILABLE_TYPES: &[MediaType] = &[TEXT_PLAIN_UTF_8, APPLICATION_WASM];

        let accept =
            accept::negotiate(&headers, AVAILABLE_TYPES).map_err(RpcGetError::AcceptHeader)?;

        let utxo = parse_utxo_query(query).map_err(RpcGetError::UtxoQuery)?;
        let (content_type, body) = match utxo {
            None => {
                if accept == &APPLICATION_WASM {
                    (APPLICATION_WASM, Bytes::from_static(wit::LEDGER_WASM))
                } else {
                    (
                        TEXT_PLAIN_UTF_8,
                        Bytes::from_static(wit::LEDGER_WIT.as_bytes()),
                    )
                }
            }
            Some((transaction, index)) => {
                let utxo = self
                    .get_utxo(transaction, index)
                    .await
                    .ok_or(RpcGetError::UtxoNotFound)?;
                let contracts = self.contracts.read().await;
                let contract = contracts
                    .get(&utxo.contract)
                    .ok_or(RpcGetError::ContractNotFound)?;
                let Some(wit) = contract.utxo_wits.get(&utxo.instance) else {
                    return Err(RpcGetError::UtxoInstanceNotFound(utxo.instance.clone()));
                };
                if accept == &APPLICATION_WASM {
                    (APPLICATION_WASM, wit.wasm.clone())
                } else {
                    (TEXT_PLAIN_UTF_8, wit.text.clone())
                }
            }
        };

        http::Response::builder()
            .header(VARY, ACCEPT.as_str())
            .header(CONTENT_TYPE, content_type.to_string())
            .header(CONTENT_LENGTH, body.len())
            .header(X_CONTENT_TYPE_OPTIONS, "nosniff")
            .body(if HEAD {
                http_body_util::Full::default()
            } else {
                http_body_util::Full::new(body)
            })
            .map_err(RpcGetError::Http)
    }

    async fn handle_rpc_post<T>(
        &self,
        headers: http::HeaderMap,
        query: Option<&str>,
        body: T,
    ) -> Result<http::Response<http_body_util::Full<Bytes>>, RpcPostError>
    where
        T: http_body::Body<Data = Bytes> + Send + 'static,
        T::Error: Into<Box<dyn Error + Send + Sync>>,
    {
        fn reject_query(query: Option<&str>) -> Result<(), RpcPostError> {
            if query.is_some() {
                Err(RpcPostError::UnexpectedQuery)
            } else {
                Ok(())
            }
        }

        fn get_by_key<'a, T>(
            vs: &'a HashMap<VerifyingKey, T>,
            key: &[u8; 32],
        ) -> Result<&'a T, GetError> {
            let key = VerifyingKey::from_bytes(key)?;
            vs.get(&key).ok_or(GetError::NotFound)
        }

        let content_type = headers
            .get(CONTENT_TYPE)
            .ok_or(RpcPostError::ContentTypeMissing)?;
        let content_type = content_type
            .to_str()
            .map_err(RpcPostError::ContentTypeToStr)?;
        let content_type =
            MediaType::parse(content_type).map_err(RpcPostError::ContentTypeParsing)?;
        let content_type = content_type.essence();
        let query = query.filter(|query| !query.is_empty());
        if content_type == APPLICATION_COSE {
            reject_query(query)?;
            return self
                .handle_envelope_post(body)
                .await
                .map_err(RpcPostError::Envelope);
        }
        if content_type != APPLICATION_WRPC {
            return Err(RpcPostError::UnsupportedContentType(
                content_type.to_string().into(),
            ));
        }
        let (Header { instance, name }, mut req) = wrpc::http::accept(Box::pin(body))
            .await
            .map_err(RpcPostError::Header)?;
        req.response
            .headers
            .insert(X_CONTENT_TYPE_OPTIONS, HeaderValue::from_static("nosniff"));
        let res = match (instance.as_str(), name.as_str()) {
            (LEDGER_ADMIN_INSTANCE, "get-nonce") => {
                reject_query(query)?;
                wrpc::serve(req, async |()| {
                    Ok((self.admin.last_nonce.load(Ordering::Relaxed),))
                })
                .await?
            }
            (LEDGER_ACCOUNT_INSTANCE, "get-balance") => {
                reject_query(query)?;
                wrpc::serve(req, async move |(key,): ([u8; 32],)| {
                    let accounts = self.accounts.read().await;
                    let balance = get_by_key(&accounts, &key)
                        .map(|account| account.balance.load(Ordering::Relaxed));
                    Ok((balance,))
                })
                .await?
            }
            (LEDGER_ACCOUNT_INSTANCE, "get-nonce") => {
                reject_query(query)?;
                wrpc::serve(req, async move |(key,): ([u8; 32],)| {
                    let accounts = self.accounts.read().await;
                    let nonce = get_by_key(&accounts, &key)
                        .map(|account| account.last_nonce.load(Ordering::Relaxed));
                    Ok((nonce,))
                })
                .await?
            }
            (LEDGER_BLOCK_INSTANCE, "get-height") => {
                reject_query(query)?;
                wrpc::serve(req, async |()| {
                    let blocks = self.blocks.read().await;
                    let height = blocks.len();
                    let height = u64::try_from(height).map_err(std::io::Error::other)?;
                    Ok((height,))
                })
                .await?
            }
            (LEDGER_BLOCK_INSTANCE, "get-block") => {
                reject_query(query)?;
                wrpc::serve(req, async move |(height,): (u64,)| {
                    let blocks = self.blocks.read().await;
                    let envelopes = usize::try_from(height)
                        .ok()
                        .and_then(|height| blocks.get(height))
                        .map(|block| {
                            block
                                .actions
                                .iter()
                                .map(|action| match action {
                                    Action::UploadContract(envelope)
                                    | Action::FundAccount(envelope)
                                    | Action::Transaction(envelope) => envelope.clone(),
                                })
                                .collect::<Vec<_>>()
                        });
                    Ok((envelopes,))
                })
                .await?
            }
            (LEDGER_CONTRACT_INSTANCE, "get-envelope") => {
                reject_query(query)?;
                wrpc::serve(req, async move |(digest,): ([u8; 32],)| {
                    let contracts = self.contracts.read().await;
                    let envelope = contracts
                        .get(&digest)
                        .map(|contract| contract.envelope.clone())
                        .ok_or(GetError::NotFound);
                    Ok((envelope,))
                })
                .await?
            }
            (LEDGER_CONTRACT_INSTANCE, "get-wasm") => {
                reject_query(query)?;
                wrpc::serve(req, async move |(digest,): ([u8; 32],)| {
                    let contracts = self.contracts.read().await;
                    let wasm = contracts
                        .get(&digest)
                        .map(|contract| contract.wasm.clone())
                        .ok_or(GetError::NotFound);
                    Ok((wasm,))
                })
                .await?
            }
            (LEDGER_TRANSACTION_INSTANCE, "get-envelope") => {
                reject_query(query)?;
                wrpc::serve(req, async move |(digest,): ([u8; 32],)| {
                    let txs = self.transactions.read().await;
                    let envelope = txs
                        .get(&digest)
                        .map(|tx| tx.envelope.clone())
                        .ok_or(GetError::NotFound);
                    Ok((envelope,))
                })
                .await?
            }
            (LEDGER_TRANSACTION_INSTANCE, "get-transaction") => {
                reject_query(query)?;
                let res = req
                    .serve_local_with(
                        Codec {
                            enc: RawCodec,
                            dec: <([u8; 32],) as Decode>::Decoder::default(),
                        },
                        async move |(digest,)| {
                            let txs = self.transactions.read().await;
                            if let Some(tx) = txs.get(&digest) {
                                Ok(tx.encoded.clone())
                            } else {
                                let mut data = BytesMut::default();
                                wrpc::pack((Err::<(), _>(GetError::NotFound),), &mut data)?;
                                Ok(data.freeze())
                            }
                        },
                    )
                    .await?;
                res.map(BodyExt::boxed_unsync)
            }
            (LEDGER_COROUTINE_INSTANCE, "get-tip") => {
                reject_query(query)?;
                wrpc::serve(
                    req,
                    async move |(id,): (bindings::starstream::ledger::types::CoroutineId,)| {
                        let coroutines = self.coroutines.read().await;
                        let tip = coroutines
                            .get(&CoroutineId::from(id))
                            .map(
                                |tip| bindings::starstream::ledger::types::TransactionInput {
                                    transaction: tip.transaction,
                                    index: tip.index,
                                },
                            )
                            .ok_or(GetError::NotFound);
                        Ok((tip,))
                    },
                )
                .await?
            }
            (LEDGER_TOKEN_INSTANCE, "get-coroutine") => {
                reject_query(query)?;
                wrpc::serve(
                    req,
                    async move |(id,): (bindings::starstream::ledger::types::TokenId,)| {
                        let tokens = self.tokens.read().await;
                        let coroutine = tokens
                            .get(&TokenRef {
                                transaction: id.transaction,
                                index: id.index,
                            })
                            .map(|coroutine| {
                                bindings::starstream::ledger::types::CoroutineId::from(*coroutine)
                            })
                            .ok_or(GetError::NotFound);
                        Ok((coroutine,))
                    },
                )
                .await?
            }
            (LEDGER_NETWORK_INSTANCE, "get-name") => {
                reject_query(query)?;
                wrpc::serve(req, async |()| Ok((&*self.network,))).await?
            }
            (LEDGER_UTXO_INSTANCE, _) => {
                let Some((transaction, index)) =
                    parse_utxo_query(query).map_err(RpcPostError::UtxoQuery)?
                else {
                    return Err(RpcPostError::UtxoQuery(UtxoQueryError::Missing));
                };

                let utxo = self
                    .get_utxo(transaction, index)
                    .await
                    .ok_or(RpcPostError::UtxoNotFound)?;
                let wasm = {
                    let contracts = self.contracts.read().await;
                    let contract = contracts
                        .get(&utxo.contract)
                        .ok_or(RpcPostError::ContractNotFound)?;
                    contract.wasm.clone()
                };
                let wasm = apply_state(&wasm, &utxo.state).map_err(RpcPostError::StateMerge)?;

                // TODO: Insert traps in place of all coordination script imports

                let mut imports = HashMap::default();
                let contract = self
                    .compile(&mut imports, &utxo.contract, &wasm)
                    .await
                    .map_err(RpcPostError::Runtime)?;

                let utxo_export = contract.get_utxo(&utxo.instance).map_err(|source| {
                    RpcPostError::UtxoInstanceNotFound {
                        instance: utxo.instance.clone(),
                        source,
                    }
                })?;
                let storage_export = utxo_export
                    .storage()
                    .ok_or(RpcPostError::UtxoStorageMissing)?;
                let method_export = contract
                    .get_utxo_method(&utxo_export, &format!("[method]utxo.{name}"))
                    .map_err(|source| RpcPostError::UtxoMethodNotFound {
                        instance: utxo.instance.clone(),
                        name,
                        source,
                    })?;

                let methods = utxo.methods.iter().copied().collect();
                let cx = Arc::new(UtxoCtx { methods });

                let storage = unpack_val(Type::Record(storage_export.ty().clone()), &utxo.storage)
                    .map_err(RpcPostError::StorageDecoding)?;

                let param_tys: Arc<[Type]> = method_export
                    .ty()
                    .params()
                    .skip(1)
                    .map(|(.., ty)| ty)
                    .collect();
                let result_tys: Arc<[Type]> = method_export.ty().results().collect();
                let mut results = vec![Val::Bool(false); result_tys.len()];
                let results = &mut results;
                let utxo_export = &utxo_export;
                let res = req
                    .serve_local_with(
                        Codec {
                            enc: TupleEncoder::new(result_tys),
                            dec: TupleDecoder::new(param_tys),
                        },
                        async move |params| {
                            let params = [Ok(Val::Bool(false))]
                                .into_iter()
                                .chain(params.into_iter().map(Val::try_from))
                                .collect::<wasmtime::Result<Vec<_>>>();
                            let mut params = params.map_err(RpcPostError::ParameterConversion)?;

                            let mut table = ResourceTable::default();
                            let cx_res = table
                                .push(UtxoContext::new(
                                    utxo.coroutine.seed,
                                    utxo.coroutine.index,
                                    Arc::clone(&cx),
                                ))
                                .map_err(RpcPostError::ResourceTable)?;

                            let ctx = Ctx {
                                table,
                                starstream: Default::default(),
                                cardano: self.cardano,
                            };
                            let mut store = wasmtime::Store::new(&self.engine, ctx);
                            store.set_fuel(self.fuel).map_err(RpcPostError::Runtime)?;
                            let cx_res = cx_res
                                .try_into_resource_any(&mut store)
                                .map_err(RpcPostError::Runtime)?;

                            let contract = contract
                                .instantiate(&mut store)
                                .await
                                .map_err(RpcPostError::execution)?;
                            let utxo = contract
                                .load_utxo(
                                    &mut store,
                                    utxo_export,
                                    storage_export,
                                    cx,
                                    [Val::Resource(cx_res), storage],
                                )
                                .await
                                .map_err(RpcPostError::execution)?;
                            params[0] = Val::Resource(utxo.resource());
                            utxo.call_method(&mut store, &method_export, &params, &mut *results)
                                .await
                                .map_err(RpcPostError::execution)?;
                            Ok(&results[..])
                        },
                    )
                    .await?;
                res.map(BodyExt::boxed_unsync)
            }
            _ => return Err(RpcPostError::FunctionNotFound { instance, name }),
        };
        let (parts, body) = res.into_parts();
        let body = body.collect().await?;
        Ok(http::Response::from_parts(
            parts,
            http_body_util::Full::new(body.to_bytes()),
        ))
    }

    /// Handle a ledger HTTP API request.
    ///
    /// A request is rejected with 503 if `max_requests` requests are already
    /// being handled, and with 408 if its body fails with an [`std::io::Error`]
    /// of kind [`std::io::ErrorKind::TimedOut`].
    pub async fn handle_http<T>(
        &self,
        req: http::Request<T>,
    ) -> http::Result<http::Response<http_body_util::Full<Bytes>>>
    where
        T: http_body::Body<Data = Bytes> + Send + 'static,
        T::Error: Into<Box<dyn Error + Send + Sync>>,
    {
        async {
            let _permit = match self.permits.try_acquire() {
                Ok(permit) => permit,
                Err(TryAcquireError::NoPermits) => {
                    return build_text_response(
                        http::StatusCode::SERVICE_UNAVAILABLE,
                        "maximum concurrent request count reached",
                    );
                }
                Err(TryAcquireError::Closed) => {
                    return build_text_response(
                        http::StatusCode::INTERNAL_SERVER_ERROR,
                        "semaphore closed",
                    );
                }
            };
            let (
                http::request::Parts {
                    method,
                    uri,
                    headers,
                    ..
                },
                body,
            ) = req.into_parts();
            let Some(pq) = uri.path_and_query() else {
                return build_text_response(
                    http::StatusCode::BAD_REQUEST,
                    "request target unsupported",
                );
            };
            let path = pq.path();
            let path = path
                .strip_suffix('/')
                .filter(|path| !path.is_empty())
                .unwrap_or(path);
            let mut path = path.split('/');
            let Some("") = path.next() else {
                return build_text_response(
                    http::StatusCode::BAD_REQUEST,
                    "request target unsupported",
                );
            };
            match (
                method.as_str(),
                path.next(),
                path.next(),
                path.next(),
                path.next(),
            ) {
                ("GET", Some("contracts"), Some(digest), None, ..) => {
                    match self.handle_contract_get::<false>(headers, digest).await {
                        Ok(res) => Ok(res),
                        Err(err) => build_text_response(err.http_status_code(), err.to_string()),
                    }
                }
                ("HEAD", Some("contracts"), Some(digest), None, ..) => {
                    match self.handle_contract_get::<true>(headers, digest).await {
                        Ok(res) => Ok(res),
                        Err(err) => build_text_response(err.http_status_code(), err.to_string()),
                    }
                }
                (_, Some("contracts"), Some(..), None, ..) => {
                    build_options_or_method_not_allowed("GET, HEAD, OPTIONS", &method, pq.path())
                }

                ("GET", Some("transactions"), Some(digest), None, ..) => {
                    match self.handle_transaction_get::<false>(headers, digest).await {
                        Ok(res) => Ok(res),
                        Err(err) => build_text_response(err.http_status_code(), err.to_string()),
                    }
                }
                ("HEAD", Some("transactions"), Some(digest), None, ..) => {
                    match self.handle_transaction_get::<true>(headers, digest).await {
                        Ok(res) => Ok(res),
                        Err(err) => build_text_response(err.http_status_code(), err.to_string()),
                    }
                }
                (_, Some("transactions"), Some(..), None, ..) => {
                    build_options_or_method_not_allowed("GET, HEAD, OPTIONS", &method, pq.path())
                }

                ("POST", Some("rpc"), None, ..) => {
                    match self.handle_rpc_post(headers, pq.query(), body).await {
                        Ok(res) => Ok(res),
                        Err(err) => build_text_response(err.http_status_code(), err.to_string()),
                    }
                }
                ("GET", Some("rpc"), None, ..) => {
                    match self.handle_rpc_get::<false>(headers, pq.query()).await {
                        Ok(res) => Ok(res),
                        Err(err) => build_text_response(err.http_status_code(), err.to_string()),
                    }
                }
                ("HEAD", Some("rpc"), None, ..) => {
                    match self.handle_rpc_get::<true>(headers, pq.query()).await {
                        Ok(res) => Ok(res),
                        Err(err) => build_text_response(err.http_status_code(), err.to_string()),
                    }
                }
                (_, Some("rpc"), None, ..) => build_options_or_method_not_allowed(
                    "GET, HEAD, OPTIONS, POST",
                    &method,
                    pq.path(),
                ),

                _ => build_text_response(
                    http::StatusCode::NOT_FOUND,
                    format!("path `{}` not found", pq.path()),
                ),
            }
        }
        .map_ok(allow_cross_origin)
        .await
    }
}
