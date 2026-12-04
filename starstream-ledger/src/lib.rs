//! Starstream ledger

use core::fmt;

use std::collections::{BTreeMap, BTreeSet};

use bytes::Bytes;
use mediatype::MediaType;
use minicbor::bytes::{ByteArray, ByteSlice};
use minicbor::{Decode, Decoder, Encode, Encoder};
use serde::Serialize;
use sha2::{Digest as _, Sha256};
use starstream_types::{encode_multihash, parse_multihash};

use crate::runtime::ModuleState;

pub use starstream_runtime::configure_wasmtime;
pub use starstream_types::{DigestParseError, encode_digest, parse_digest};

#[cfg(feature = "client")]
pub mod client;
#[cfg(feature = "server")]
pub mod server;

pub mod cose;
pub mod runtime;
pub mod wrpc;

pub const FUND_CONTEXT: u8 = 0;
pub const PUBLISH_CONTEXT: u8 = 1;
pub const TRANSACTION_CONTEXT: u8 = 2;

/// COSE media type
pub const APPLICATION_COSE: MediaType =
    MediaType::new(mediatype::names::APPLICATION, mediatype::names::COSE);

/// Wasm media type
pub const APPLICATION_WASM: MediaType =
    MediaType::new(mediatype::names::APPLICATION, mediatype::names::WASM);

/// wRPC media type
pub const APPLICATION_WRPC: MediaType = MediaType::new(
    mediatype::names::APPLICATION,
    mediatype::Name::new_unchecked("vnd.bytecodealliance.wrpc"),
);

#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd, Encode, Decode, Serialize)]
pub struct Fund {
    #[n(0)]
    pub nonce: u64,
    #[cbor(n(1), with = "minicbor::bytes")]
    #[serde(serialize_with = "serialize_bytes")]
    pub account: [u8; 32],
    #[n(2)]
    pub amount: u64,
}

#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd, Encode, Decode, Serialize)]
pub struct Publish {
    #[n(0)]
    pub nonce: u64,
    #[cbor(n(1), with = "minicbor::bytes")]
    #[serde(serialize_with = "serialize_wasm")]
    pub wasm: Box<[u8]>,
}

#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd, Encode, Decode, Serialize)]
pub struct TransactionEvent {
    #[n(0)]
    pub abi_name: Box<str>,
    #[n(1)]
    pub name: Box<str>,
    #[cbor(n(2), with = "minicbor::bytes")]
    #[serde(serialize_with = "serialize_bytes")]
    pub params: Box<[u8]>,
}

#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd, Encode, Decode, Serialize)]
pub struct TransactionInput {
    #[cbor(
        n(0),
        encode_with = "encode_cbor_digest",
        decode_with = "decode_cbor_digest"
    )]
    #[serde(serialize_with = "serialize_digest")]
    pub transaction: [u8; 32],
    #[n(1)]
    pub index: u32,
}

impl TransactionInput {
    pub fn new(transaction: [u8; 32], index: u32) -> Self {
        Self { transaction, index }
    }
}

/// Token minted as the `index`-th token of `transaction`.
#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd, Encode, Decode, Serialize)]
pub struct TokenId {
    #[cbor(
        n(0),
        encode_with = "encode_cbor_digest",
        decode_with = "decode_cbor_digest"
    )]
    #[serde(serialize_with = "serialize_digest")]
    pub transaction: [u8; 32],
    #[n(1)]
    pub index: u32,
}

#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd, Encode, Decode, Serialize)]
pub enum TokenOrigin {
    /// Minted in this transaction, numbered in mint order.
    #[n(0)]
    Minted(#[n(0)] u32),
    /// Minted in an earlier transaction.
    #[n(1)]
    Carried(#[n(0)] TokenId),
}

#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd, Encode, Decode, Serialize)]
pub struct TransactionToken {
    #[cbor(
        n(0),
        encode_with = "encode_cbor_digest",
        decode_with = "decode_cbor_digest"
    )]
    #[serde(serialize_with = "serialize_digest")]
    pub contract: [u8; 32],
    #[n(1)]
    pub instance: Box<str>,
    #[cbor(n(2), with = "minicbor::bytes")]
    #[serde(serialize_with = "serialize_bytes")]
    pub storage: Box<[u8]>,
    #[n(3)]
    pub origin: TokenOrigin,
}

impl fmt::Display for TokenId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}:{}", encode_digest(&self.transaction), self.index)
    }
}

#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd, Encode, Decode, Serialize)]
pub struct TransactionOutput {
    #[cbor(
        n(0),
        encode_with = "encode_cbor_digest",
        decode_with = "decode_cbor_digest"
    )]
    #[serde(serialize_with = "serialize_digest")]
    pub contract: [u8; 32],
    #[n(1)]
    pub instance: Box<str>,
    #[n(2)]
    #[serde(serialize_with = "serialize_methods")]
    pub methods: BTreeSet<(u64, u64, u64, u64)>,
    #[cbor(n(3), with = "minicbor::bytes")]
    #[serde(serialize_with = "serialize_bytes")]
    pub storage: Box<[u8]>,
    #[n(4)]
    pub state: Vec<ModuleState>,
    #[n(5)]
    pub input: Option<u32>,
    #[n(6)]
    pub tokens: Vec<TransactionToken>,
}

#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd, Encode, Decode, Serialize)]
pub struct Transaction {
    #[n(0)]
    pub inputs: Vec<TransactionInput>,
    #[n(1)]
    pub outputs: Vec<TransactionOutput>,
    #[n(2)]
    pub events: Vec<TransactionEvent>,
    #[cbor(n(3), with = "minicbor::bytes")]
    #[serde(serialize_with = "serialize_proof")]
    pub proof: Box<[u8]>,
    #[cbor(n(4), encode_with = "encode_nonces", decode_with = "decode_nonces")]
    #[serde(serialize_with = "serialize_nonces")]
    pub nonces: BTreeMap<[u8; 32], u64>,
    #[n(5)]
    pub required_signers: BTreeSet<u64>,
}

fn encode_nonces<C, W: minicbor::encode::Write>(
    nonces: &BTreeMap<[u8; 32], u64>,
    e: &mut Encoder<W>,
    _: &mut C,
) -> Result<(), minicbor::encode::Error<W::Error>> {
    let len = u64::try_from(nonces.len()).map_err(minicbor::encode::Error::message)?;
    e.map(len)?;
    for (key, nonce) in nonces {
        e.bytes(key)?;
        e.u64(*nonce)?;
    }
    Ok(())
}

fn decode_nonces<C>(
    d: &mut Decoder<'_>,
    _: &mut C,
) -> Result<BTreeMap<[u8; 32], u64>, minicbor::decode::Error> {
    let mut nonces = BTreeMap::default();
    for entry in d.map_iter::<ByteArray<32>, u64>()? {
        let (key, nonce) = entry?;
        let key = key.into();
        if nonces
            .last_key_value()
            .is_some_and(|(last, ..)| *last >= key)
        {
            return Err(minicbor::decode::Error::message(
                "nonce keys must be in strictly ascending order",
            ));
        }
        nonces.insert(key, nonce);
    }
    Ok(nonces)
}

fn encode_cbor_digest<C, W: minicbor::encode::Write>(
    digest: &[u8; 32],
    e: &mut Encoder<W>,
    _: &mut C,
) -> Result<(), minicbor::encode::Error<W::Error>> {
    e.bytes(&encode_multihash(digest))?;
    Ok(())
}

fn decode_cbor_digest<C>(
    d: &mut Decoder<'_>,
    _: &mut C,
) -> Result<[u8; 32], minicbor::decode::Error> {
    let pos = d.position();
    let multihash = d.bytes()?;
    parse_multihash(multihash).map_err(|err| minicbor::decode::Error::custom(err).at(pos))
}

fn serialize_bytes<S: serde::Serializer>(bytes: &[u8], serializer: S) -> Result<S::Ok, S::Error> {
    if serializer.is_human_readable() {
        serializer.serialize_str(&hex::encode(bytes))
    } else {
        serializer.serialize_bytes(bytes)
    }
}

fn serialize_digest<S: serde::Serializer>(
    digest: &[u8; 32],
    serializer: S,
) -> Result<S::Ok, S::Error> {
    serializer.serialize_str(&encode_digest(digest))
}

/// Human-readable output shows the size and SHA-256 of a proof, not its bytes.
fn serialize_proof<S: serde::Serializer>(proof: &[u8], serializer: S) -> Result<S::Ok, S::Error> {
    use serde::ser::SerializeStruct as _;

    if !serializer.is_human_readable() || proof.is_empty() {
        return serialize_bytes(proof, serializer);
    }
    let mut summary = serializer.serialize_struct("Proof", 2)?;
    summary.serialize_field("bytes", &proof.len())?;
    summary.serialize_field("sha256", &hex::encode(Sha256::digest(proof)))?;
    summary.end()
}

fn serialize_methods<S: serde::Serializer>(
    methods: &BTreeSet<(u64, u64, u64, u64)>,
    serializer: S,
) -> Result<S::Ok, S::Error> {
    if !serializer.is_human_readable() {
        return methods.serialize(serializer);
    }
    serializer.collect_seq(methods.iter().map(|(a, b, c, d)| {
        let mut digest = [0; 32];
        digest[..8].copy_from_slice(&a.to_le_bytes());
        digest[8..16].copy_from_slice(&b.to_le_bytes());
        digest[16..24].copy_from_slice(&c.to_le_bytes());
        digest[24..].copy_from_slice(&d.to_le_bytes());
        hex::encode(digest)
    }))
}

fn serialize_nonces<S: serde::Serializer>(
    nonces: &BTreeMap<[u8; 32], u64>,
    serializer: S,
) -> Result<S::Ok, S::Error> {
    if !serializer.is_human_readable() {
        return nonces.serialize(serializer);
    }
    serializer.collect_map(nonces.iter().map(|(key, nonce)| (hex::encode(key), nonce)))
}

fn serialize_wasm<S: serde::Serializer>(wasm: &[u8], serializer: S) -> Result<S::Ok, S::Error> {
    if !serializer.is_human_readable() {
        return serializer.serialize_bytes(wasm);
    }
    let wat = wasmprinter::print_bytes(wasm).map_err(serde::ser::Error::custom)?;
    serializer.serialize_str(&wat)
}

#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd)]
pub enum Message {
    Fund(Fund),
    Publish(Publish),
    Transaction(Transaction),
}

impl Transaction {
    /// Compute the digest identifying this transaction: SHA-256 of its CBOR encoding.
    pub fn digest(&self) -> Result<[u8; 32], minicbor::encode::Error<core::convert::Infallible>> {
        let cbor = minicbor::to_vec(self)?;
        Ok(Sha256::digest(cbor).into())
    }
}

impl Message {
    pub const fn context(&self) -> u8 {
        match self {
            Self::Fund(..) => FUND_CONTEXT,
            Self::Publish(..) => PUBLISH_CONTEXT,
            Self::Transaction(..) => TRANSACTION_CONTEXT,
        }
    }

    /// Compute the digest identifying the message payload.
    pub fn payload_digest(
        &self,
    ) -> Result<[u8; 32], minicbor::encode::Error<core::convert::Infallible>> {
        match self {
            Self::Fund(fund) => {
                let cbor = minicbor::to_vec(fund)?;
                Ok(Sha256::digest(cbor).into())
            }
            Self::Publish(Publish { wasm, .. }) => Ok(Sha256::digest(wasm).into()),
            Self::Transaction(tx) => tx.digest(),
        }
    }
}

#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd)]
pub struct Envelope {
    pub network: Box<str>,
    pub message: Message,
}

impl<C> Encode<C> for Envelope {
    fn encode<W: minicbor::encode::Write>(
        &self,
        e: &mut minicbor::Encoder<W>,
        ctx: &mut C,
    ) -> Result<(), minicbor::encode::Error<W::Error>> {
        e.array(3)?;
        e.str(&self.network)?;
        e.u8(self.message.context())?;
        match &self.message {
            Message::Fund(pld) => pld.encode(e, ctx),
            Message::Publish(pld) => pld.encode(e, ctx),
            Message::Transaction(pld) => pld.encode(e, ctx),
        }
    }
}

impl<'b, C> Decode<'b, C> for Envelope {
    fn decode(d: &mut minicbor::Decoder<'b>, ctx: &mut C) -> Result<Self, minicbor::decode::Error> {
        let pos = d.position();
        let n = d.array()?;
        if n != Some(3) {
            return Err(
                minicbor::decode::Error::message("envelope must be a 3-element array").at(pos),
            );
        }
        let network = d.str()?;
        let pos = d.position();
        let context = d.u8()?;
        let message = match context {
            FUND_CONTEXT => {
                let pld = d.decode_with(ctx)?;
                Message::Fund(pld)
            }
            PUBLISH_CONTEXT => {
                let pld = d.decode_with(ctx)?;
                Message::Publish(pld)
            }
            TRANSACTION_CONTEXT => {
                let pld = d.decode_with(ctx)?;
                Message::Transaction(pld)
            }
            _ => return Err(minicbor::decode::Error::message("unknown envelope context").at(pos)),
        };
        Ok(Self {
            network: network.into(),
            message,
        })
    }
}

pub enum Action {
    UploadContract(Bytes),
    FundAccount(Bytes),
    Transaction(Bytes),
}

pub struct Block {
    pub actions: Box<[Action]>,
}

/// Encode a ledger state: a CBOR array of `blocks`, each an array of signed
/// envelopes as byte strings.
pub fn encode_state(
    blocks: impl IntoIterator<Item = impl IntoIterator<Item = impl AsRef<[u8]>>>,
) -> Result<Vec<u8>, minicbor::encode::Error<core::convert::Infallible>> {
    let blocks: Vec<Vec<_>> = blocks
        .into_iter()
        .map(|block| block.into_iter().collect())
        .collect();
    let blocks: Vec<Vec<&ByteSlice>> = blocks
        .iter()
        .map(|block| {
            block
                .iter()
                .map(|envelope| envelope.as_ref().into())
                .collect()
        })
        .collect();
    minicbor::to_vec(blocks)
}

/// Decode a ledger state encoded by [`encode_state`].
pub fn decode_state(buf: &[u8]) -> Result<Vec<Vec<Bytes>>, minicbor::decode::Error> {
    let mut d = Decoder::new(buf);
    let blocks: Vec<Vec<&ByteSlice>> = d.decode()?;
    if d.position() != buf.len() {
        return Err(minicbor::decode::Error::message("trailing data").at(d.position()));
    }
    Ok(blocks
        .into_iter()
        .map(|block| {
            block
                .into_iter()
                .map(|envelope| Bytes::copy_from_slice(envelope))
                .collect()
        })
        .collect())
}

/// The Cardano context a contract can observe via the `starstream:std/cardano`
/// host functions.
#[derive(Clone, Copy, Debug, Default)]
pub struct CardanoCtx {
    /// Block height reported to the guest via `cardano#block-height`.
    pub block_height: i64,
    /// Current slot reported to the guest via `cardano#current-slot`.
    pub current_slot: i64,
}

#[cfg(test)]
mod tests {
    use super::*;

    fn transaction(proof: &[u8]) -> Transaction {
        Transaction {
            inputs: vec![TransactionInput::new([3; 32], 1)],
            outputs: Vec::new(),
            events: Vec::new(),
            proof: proof.into(),
            nonces: BTreeMap::from([([1; 32], 1), ([2; 32], 2)]),
            required_signers: Default::default(),
        }
    }

    #[test]
    fn human_readable_output_summarizes_the_proof() {
        let proof = [7; 1000];
        let toml = toml::to_string_pretty(&transaction(&proof)).unwrap();
        assert!(toml.contains("bytes = 1000"), "{toml}");
        assert!(
            toml.contains(&format!(
                "sha256 = \"{}\"",
                hex::encode(Sha256::digest(proof))
            )),
            "{toml}"
        );
        assert!(!toml.contains(&hex::encode(proof)), "{toml}");

        let empty = toml::to_string_pretty(&transaction(&[])).unwrap();
        assert!(empty.contains("proof = \"\""), "{empty}");
    }

    #[test]
    fn the_encoded_transaction_keeps_the_proof_bytes() {
        let tx = transaction(&[7; 1000]);
        let decoded: Transaction = minicbor::decode(&minicbor::to_vec(&tx).unwrap()).unwrap();
        assert_eq!(decoded, tx);
    }

    #[test]
    fn digests_must_be_sha2_256_multihashes() {
        let mut e = Encoder::new(Vec::default());
        encode_cbor_digest(&[3; 32], &mut e, &mut ()).unwrap();
        let mut d = Decoder::new(e.writer());
        assert_eq!(d.bytes().unwrap(), [&[0x12, 0x20][..], &[3; 32]].concat());

        for multihash in [
            [&[0x13, 0x20][..], &[3; 32]].concat(),
            [&[0x12, 0x1f][..], &[3; 31]].concat(),
            [&[0x12, 0x20][..], &[3; 33]].concat(),
            [&[0x92, 0x00, 0x20][..], &[3; 32]].concat(),
        ] {
            let mut e = Encoder::new(Vec::default());
            e.bytes(&multihash).unwrap();
            let mut d = Decoder::new(e.writer());
            decode_cbor_digest(&mut d, &mut ()).expect_err("non-sha2-256 digests must be rejected");
        }
    }

    #[test]
    fn nonce_keys_must_be_strictly_ascending() {
        for keys in [[[2; 32], [1; 32]], [[1; 32], [1; 32]]] {
            let mut e = Encoder::new(Vec::default());
            e.map(2).unwrap();
            for key in keys {
                e.bytes(&key).unwrap();
                e.u64(1).unwrap();
            }
            let mut d = Decoder::new(e.writer());
            decode_nonces(&mut d, &mut ()).expect_err("unordered keys must be rejected");
        }
    }

    #[test]
    fn state_round_trips_and_rejects_trailing_data() {
        let blocks = vec![
            vec![Bytes::from_static(b"a"), Bytes::from_static(b"bc")],
            vec![Bytes::from_static(b"d")],
        ];
        let mut buf = encode_state(&blocks).unwrap();
        assert_eq!(decode_state(&buf).unwrap(), blocks);

        buf.push(0);
        decode_state(&buf).expect_err("trailing data must be rejected");
    }
}
