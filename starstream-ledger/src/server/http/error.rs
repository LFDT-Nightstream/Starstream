use std::sync::Arc;

use mediatype::MediaType;
use thiserror::Error;
use wrpc::{FrameDecodeError, HeaderDecodeError, PackError, ReceiveError, ServeError};

use crate::cose::EnvelopeReadError;
use crate::wrpc::LEDGER_UTXO_INSTANCE;
use crate::{APPLICATION_COSE, APPLICATION_WRPC, DigestParseError, TokenId, encode_digest};

#[derive(Debug, Error)]
pub enum ContractGetError {
    #[error("failed to parse contract digest: {0}")]
    DigestParsing(DigestParseError),
    #[error("contract not found")]
    ContractNotFound,
    #[error(transparent)]
    AcceptHeader(AcceptHeaderError),
    #[error(transparent)]
    Http(http::Error),
}

impl ContractGetError {
    pub fn http_status_code(&self) -> http::StatusCode {
        match self {
            Self::DigestParsing(..) => http::StatusCode::BAD_REQUEST,
            Self::ContractNotFound => http::StatusCode::NOT_FOUND,
            Self::AcceptHeader(err) => err.http_status_code(),
            Self::Http(..) => http::StatusCode::INTERNAL_SERVER_ERROR,
        }
    }
}

impl EnvelopeReadError {
    fn http_status_code(&self) -> http::StatusCode {
        match self {
            Self::TagDecoding(..)
            | Self::UnsupportedTag(..)
            | Self::CoseSign1Parsing(..)
            | Self::CoseSignParsing(..)
            | Self::NonCanonical
            | Self::PayloadMissing
            | Self::Decoding(..)
            | Self::SignatureMissing
            | Self::UnprotectedHeader
            | Self::CriticalHeader
            | Self::Algorithm
            | Self::KeyIdFormat
            | Self::Key(..) => http::StatusCode::BAD_REQUEST,
            Self::SignatureVerification(..) => http::StatusCode::UNAUTHORIZED,
            Self::Reencoding(..) => http::StatusCode::INTERNAL_SERVER_ERROR,
        }
    }
}

#[derive(Debug, Error)]
pub enum PublishPostError {
    #[error("expected exactly one signer, got {0}")]
    SignerCount(usize),
    #[error("invalid Wasm: {0}")]
    Wasm(wasmparser::BinaryReaderError),
    #[error("failed to build contract WIT: {0:#}")]
    Wit(anyhow::Error),
    #[error("contract not supported: {0}")]
    UnsupportedContract(starstream_proving_runtime::TemplateBuildError),
    #[error("contract `{}` already exists", encode_digest(.0))]
    AlreadyExists([u8; 32]),
    #[error("account ID `{}` not found", hex::encode(.0))]
    AccountNotFound([u8; 32]),
    #[error("nonce must be higher than {last_nonce}, got {nonce}")]
    NonceTooLow { last_nonce: u64, nonce: u64 },
    #[error("balance insufficient, required at least {required}, available {available}")]
    InsufficientBalance { required: u64, available: u64 },
    #[error(transparent)]
    Http(http::Error),
}

impl PublishPostError {
    pub fn http_status_code(&self) -> http::StatusCode {
        match self {
            Self::SignerCount(..)
            | Self::Wasm(..)
            | Self::Wit(..)
            | Self::UnsupportedContract(..) => http::StatusCode::BAD_REQUEST,
            Self::AlreadyExists(..) | Self::NonceTooLow { .. } => http::StatusCode::CONFLICT,
            Self::AccountNotFound(..) | Self::InsufficientBalance { .. } => {
                http::StatusCode::PAYMENT_REQUIRED
            }
            Self::Http(..) => http::StatusCode::INTERNAL_SERVER_ERROR,
        }
    }
}

#[derive(Debug, Error)]
pub enum FundPostError {
    #[error("expected exactly one signer, got {0}")]
    SignerCount(usize),
    #[error("fund transaction account is not a valid Ed25519 public key: {0}")]
    Key(ed25519_dalek::SignatureError),
    #[error("fund transaction account is a weak Ed25519 public key")]
    WeakKey,
    #[error("signer `{}` is not the admin account", hex::encode(.0))]
    NotAdmin([u8; 32]),
    #[error("nonce must be higher than {last_nonce}, got {nonce}")]
    NonceTooLow { last_nonce: u64, nonce: u64 },
    #[error(transparent)]
    Http(http::Error),
}

impl FundPostError {
    pub fn http_status_code(&self) -> http::StatusCode {
        match self {
            Self::SignerCount(..) | Self::Key(..) | Self::WeakKey => http::StatusCode::BAD_REQUEST,
            Self::NotAdmin(..) => http::StatusCode::FORBIDDEN,
            Self::NonceTooLow { .. } => http::StatusCode::CONFLICT,
            Self::Http(..) => http::StatusCode::INTERNAL_SERVER_ERROR,
        }
    }
}

#[derive(Debug, Error)]
pub enum TransactionGetError {
    #[error("failed to parse transaction digest: {0}")]
    DigestParsing(DigestParseError),
    #[error("transaction not found")]
    TransactionNotFound,
    #[error(transparent)]
    AcceptHeader(AcceptHeaderError),
    #[error(transparent)]
    Http(http::Error),
}

impl TransactionGetError {
    pub fn http_status_code(&self) -> http::StatusCode {
        match self {
            Self::DigestParsing(..) => http::StatusCode::BAD_REQUEST,
            Self::TransactionNotFound => http::StatusCode::NOT_FOUND,
            Self::AcceptHeader(err) => err.http_status_code(),
            Self::Http(..) => http::StatusCode::INTERNAL_SERVER_ERROR,
        }
    }
}

#[derive(Debug, Error)]
pub enum TransactionPostError {
    #[error("failed to encode transaction as CBOR: {0}")]
    CborEncoding(minicbor::encode::Error<core::convert::Infallible>),
    #[error("failed to encode transaction as wRPC: {}", format_error_chain(.0))]
    WrpcEncoding(PackError),
    #[error("transaction `{}` already exists", encode_digest(.0))]
    AlreadyExists([u8; 32]),
    #[error("duplicate input")]
    InputDuplicate,
    #[error("input not found")]
    InputNotFound,
    #[error("input not authorized")]
    InputUnauthorized,
    #[error("transaction input index does not fit in usize")]
    InputIndexOverflow,
    #[error("nonce for `{}`, which did not sign the transaction", hex::encode(.0))]
    NonceUnsigned([u8; 32]),
    #[error("signer `{}` has no nonce", hex::encode(.0))]
    NonceMissing([u8; 32]),
    #[error("nonce of `{}` must be higher than {last_nonce}, got {nonce}", hex::encode(.key))]
    NonceTooLow {
        key: [u8; 32],
        last_nonce: u64,
        nonce: u64,
    },
    #[error("output continues input {0}, which does not exist")]
    OutputInputNotFound(u32),
    #[error("input {0} is continued by more than one output")]
    OutputInputDuplicate(u32),
    #[error("output continues input {0} with a different contract, instance or coroutine")]
    OutputCoroutineMismatch(u32),
    #[error("output {0} creates a coroutine with another seed or a duplicate index")]
    OutputCoroutineInvalid(u32),
    #[error("tokens attached to input {0} are not carried over")]
    InputTokensDropped(u32),
    #[error("token mint index {0} is used more than once")]
    TokenMintDuplicate(u32),
    #[error("token `{0}` is not attached to an input or is carried over more than once")]
    TokenUnavailable(TokenId),
    #[error("token `{0}` is carried over with a different contract or instance")]
    TokenMismatch(TokenId),
    #[error(transparent)]
    Http(http::Error),
}

impl TransactionPostError {
    pub fn http_status_code(&self) -> http::StatusCode {
        match self {
            Self::InputDuplicate
            | Self::InputIndexOverflow
            | Self::NonceUnsigned(..)
            | Self::NonceMissing(..)
            | Self::OutputInputNotFound(..)
            | Self::OutputInputDuplicate(..)
            | Self::OutputCoroutineMismatch(..)
            | Self::OutputCoroutineInvalid(..)
            | Self::InputTokensDropped(..)
            | Self::TokenMintDuplicate(..)
            | Self::TokenUnavailable(..)
            | Self::TokenMismatch(..) => http::StatusCode::BAD_REQUEST,
            Self::AlreadyExists(..) | Self::NonceTooLow { .. } => http::StatusCode::CONFLICT,
            Self::InputNotFound => http::StatusCode::NOT_FOUND,
            Self::InputUnauthorized => http::StatusCode::FORBIDDEN,
            Self::CborEncoding(..) | Self::WrpcEncoding(..) | Self::Http(..) => {
                http::StatusCode::INTERNAL_SERVER_ERROR
            }
        }
    }
}

#[derive(Debug, Error)]
pub enum EnvelopePostError {
    #[error("body exceeds {0}-byte limit")]
    BodyTooLarge(usize),
    #[error("timed out reading body")]
    BodyTimeout,
    #[error(transparent)]
    Body(Box<dyn std::error::Error + Send + Sync>),
    #[error("unexpected network `{got}`, expected `{expected}`")]
    Network { got: Box<str>, expected: Arc<str> },
    #[error(transparent)]
    Envelope(EnvelopeReadError),
    #[error(transparent)]
    Fund(FundPostError),
    #[error(transparent)]
    Publish(PublishPostError),
    #[error(transparent)]
    Transaction(TransactionPostError),
}

impl EnvelopePostError {
    pub fn http_status_code(&self) -> http::StatusCode {
        match self {
            Self::Body(..) | Self::Network { .. } => http::StatusCode::BAD_REQUEST,
            Self::BodyTooLarge(..) => http::StatusCode::PAYLOAD_TOO_LARGE,
            Self::BodyTimeout => http::StatusCode::REQUEST_TIMEOUT,
            Self::Envelope(err) => err.http_status_code(),
            Self::Fund(err) => err.http_status_code(),
            Self::Publish(err) => err.http_status_code(),
            Self::Transaction(err) => err.http_status_code(),
        }
    }
}

#[derive(Debug, Error)]
pub enum RpcPostError {
    #[error(transparent)]
    ContentTypeToStr(http::header::ToStrError),
    #[error(transparent)]
    ContentTypeParsing(mediatype::MediaTypeError),
    #[error("expected `{APPLICATION_COSE}` or `{APPLICATION_WRPC}` content-type, got `{0}`")]
    UnsupportedContentType(Box<str>),
    #[error("missing content-type, expected `{APPLICATION_COSE}` or `{APPLICATION_WRPC}`")]
    ContentTypeMissing,
    #[error(transparent)]
    Envelope(EnvelopePostError),
    #[error("failed to read wRPC invocation header: {}", format_error_chain(.0))]
    Header(HeaderDecodeError),
    #[error("function `{name}` not found in instance `{instance}`")]
    FunctionNotFound { instance: String, name: String },
    #[error(transparent)]
    UtxoQuery(UtxoQueryError),
    #[error("query parameters are only supported for `{LEDGER_UTXO_INSTANCE}` functions")]
    UnexpectedQuery,
    #[error("UTXO not found")]
    UtxoNotFound,
    #[error("contract not found")]
    ContractNotFound,
    #[error("failed to merge UTXO state into contract: {0:#}")]
    StateMerge(anyhow::Error),
    #[error("failed to decode UTXO storage: {0:#}")]
    StorageDecoding(wasmtime::Error),
    #[error("UTXO instance `{instance}` not found: {source:#}")]
    UtxoInstanceNotFound {
        instance: Box<str>,
        source: wasmtime::Error,
    },
    #[error("method `{name}` not found in UTXO instance `{instance}`: {source:#}")]
    UtxoMethodNotFound {
        instance: Box<str>,
        name: String,
        source: wasmtime::Error,
    },
    #[error("UTXO storage missing")]
    UtxoStorageMissing,
    #[error("failed to receive request: {}", format_error_chain(.0))]
    Request(ReceiveError),
    #[error("failed to convert parameters: {0:#}")]
    ParameterConversion(wasmtime::Error),
    #[error("runtime failed: {0:#}")]
    Runtime(wasmtime::Error),
    #[error("execution trapped: {0}")]
    Trap(wasmtime::Trap),
    #[error("resource table error: {0}")]
    ResourceTable(wasmtime::component::ResourceTableError),
    #[error("handler dropped an unread parameter")]
    Unread,
    #[error("handler failed: {0}")]
    Handler(std::io::Error),
    #[error("failed to encode result: {0}")]
    ResultEncoding(std::io::Error),
}

impl From<RpcPostError> for std::io::Error {
    fn from(err: RpcPostError) -> Self {
        Self::other(err)
    }
}

impl From<ServeError> for RpcPostError {
    fn from(err: ServeError) -> Self {
        match err {
            ServeError::Request(err) => Self::Request(err),
            ServeError::Unread => Self::Unread,
            ServeError::Handler(err) => err.downcast().unwrap_or_else(Self::Handler),
            ServeError::Response(err) => Self::ResultEncoding(err),
        }
    }
}

impl RpcPostError {
    pub(super) fn execution(err: wasmtime::Error) -> Self {
        match err.downcast() {
            Ok(trap) => Self::Trap(trap),
            Err(err) => Self::Runtime(err),
        }
    }

    pub fn http_status_code(&self) -> http::StatusCode {
        match self {
            Self::Envelope(err) => err.http_status_code(),
            Self::Header(HeaderDecodeError::Io(err))
            | Self::Request(ReceiveError::Frame(FrameDecodeError::Io(err)))
                if err.kind() == std::io::ErrorKind::TimedOut =>
            {
                http::StatusCode::REQUEST_TIMEOUT
            }
            Self::UnsupportedContentType(..) | Self::ContentTypeMissing => {
                http::StatusCode::UNSUPPORTED_MEDIA_TYPE
            }
            Self::ContentTypeToStr(..)
            | Self::ContentTypeParsing(..)
            | Self::Header(..)
            | Self::UtxoQuery(..)
            | Self::UnexpectedQuery
            | Self::Request(..)
            | Self::UtxoStorageMissing => http::StatusCode::BAD_REQUEST,
            Self::FunctionNotFound { .. }
            | Self::UtxoNotFound
            | Self::ContractNotFound
            | Self::UtxoInstanceNotFound { .. }
            | Self::UtxoMethodNotFound { .. } => http::StatusCode::NOT_FOUND,
            Self::Trap(..) => http::StatusCode::UNPROCESSABLE_ENTITY,
            Self::StateMerge(..)
            | Self::StorageDecoding(..)
            | Self::Runtime(..)
            | Self::ParameterConversion(..)
            | Self::ResourceTable(..)
            | Self::Unread
            | Self::Handler(..)
            | Self::ResultEncoding(..) => http::StatusCode::INTERNAL_SERVER_ERROR,
        }
    }
}

#[derive(Debug, Error)]
pub enum RpcGetError {
    #[error(transparent)]
    AcceptHeader(AcceptHeaderError),
    #[error(transparent)]
    UtxoQuery(UtxoQueryError),
    #[error("UTXO not found")]
    UtxoNotFound,
    #[error("contract not found")]
    ContractNotFound,
    #[error("UTXO instance `{0}` not found")]
    UtxoInstanceNotFound(Box<str>),
    #[error(transparent)]
    Http(http::Error),
}

impl RpcGetError {
    pub fn http_status_code(&self) -> http::StatusCode {
        match self {
            Self::AcceptHeader(err) => err.http_status_code(),
            Self::UtxoQuery(..) => http::StatusCode::BAD_REQUEST,
            Self::UtxoNotFound | Self::ContractNotFound | Self::UtxoInstanceNotFound(..) => {
                http::StatusCode::NOT_FOUND
            }
            Self::Http(..) => http::StatusCode::INTERNAL_SERVER_ERROR,
        }
    }
}

#[derive(Debug, Error)]
pub enum UtxoQueryError {
    #[error("unknown query parameter `{0}`, expected `transaction` and `index`")]
    UnknownParameter(Box<str>),
    #[error("query parameter `{0}` specified more than once")]
    DuplicateParameter(Box<str>),
    #[error("`transaction` and `index` query parameters missing")]
    Missing,
    #[error("`transaction` query parameter missing")]
    TransactionMissing,
    #[error("`index` query parameter missing")]
    IndexMissing,
    #[error("failed to parse transaction digest: {0}")]
    TransactionDigestParsing(DigestParseError),
    #[error("failed to parse UTXO index: {0}")]
    IndexParsing(core::num::ParseIntError),
    #[error("UTXO index does not fit in usize")]
    IndexOverflow,
}

fn format_error_chain(err: &dyn core::error::Error) -> String {
    let mut msg = err.to_string();
    let mut source = err.source();
    while let Some(err) = source {
        msg.push_str(": ");
        msg.push_str(&err.to_string());
        source = err.source();
    }
    msg
}

fn format_media_types(available: &[MediaType<'_>]) -> String {
    available
        .iter()
        .map(|mt| format!("`{mt}`"))
        .collect::<Vec<_>>()
        .join(", ")
}

#[derive(Debug, Error)]
pub enum AcceptHeaderError {
    #[error("malformed `Accept` header")]
    Malformed,
    #[error("invalid `Accept` quality value `{0}`")]
    Quality(String),
    #[error("`Accept` media range has more than one weight")]
    QualityDuplicate,
    #[error("no acceptable media type, available: {}", format_media_types(.0))]
    NotAcceptable(&'static [MediaType<'static>]),
}

impl AcceptHeaderError {
    pub fn http_status_code(&self) -> http::StatusCode {
        match self {
            Self::Malformed | Self::Quality(..) | Self::QualityDuplicate => {
                http::StatusCode::BAD_REQUEST
            }
            Self::NotAcceptable(..) => http::StatusCode::NOT_ACCEPTABLE,
        }
    }
}
