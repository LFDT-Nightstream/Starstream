use thiserror::Error;

/// The [multihash] code of sha2-256.
///
/// [multihash]: https://github.com/multiformats/multihash
const MULTIHASH_SHA2_256: u64 = 0x12;

#[derive(Debug, Error)]
pub enum DigestParseError {
    #[error(transparent)]
    Base(multibase::Error),
    #[error(transparent)]
    Hash(multihash::Error),
    #[error("unexpected multihash code `{0}`")]
    Code(u64),
    #[error("unexpected multihash size {0}")]
    Size(u8),
    #[error(
        "digest is not `b` followed by 55 characters from a-z and 2-7, the base32-lower multibase encoding of a sha2-256 multihash"
    )]
    NotCanonical,
}

/// Parse a digest from its canonical text form, the one [`encode_digest`] produces.
pub fn parse_digest(s: &str) -> Result<[u8; 32], DigestParseError> {
    if s.len() != 56 || !s.starts_with('b') {
        return Err(DigestParseError::NotCanonical);
    }
    let (_, buf) = multibase::decode(s).map_err(DigestParseError::Base)?;
    let digest = parse_multihash(&buf)?;
    if encode_digest(&digest) != s {
        return Err(DigestParseError::NotCanonical);
    }
    Ok(digest)
}

/// Parse a binary sha2-256 multihash into the raw SHA-256 digest.
pub fn parse_multihash(buf: &[u8]) -> Result<[u8; 32], DigestParseError> {
    let mh = multihash::Multihash::<32>::from_bytes(buf).map_err(DigestParseError::Hash)?;
    let (code, digest, size) = mh.into_inner();
    if code != MULTIHASH_SHA2_256 {
        return Err(DigestParseError::Code(code));
    }
    if size != 32 {
        return Err(DigestParseError::Size(size));
    }
    Ok(digest)
}

/// Encode a raw SHA-256 contract digest in the canonical ledger form: the
/// multibase base32-lower encoding of its sha2-256 multihash. The result is
/// always a 56-character lowercase alphanumeric string starting with `b` — a
/// valid component-model label and URL path segment.
pub fn encode_digest(digest: &[u8; 32]) -> String {
    multibase::encode(multibase::Base::Base32Lower, encode_multihash(digest))
}

/// Encode a raw SHA-256 digest as a binary sha2-256 multihash.
pub fn encode_multihash(digest: &[u8; 32]) -> Vec<u8> {
    let Ok(digest) = multihash::Multihash::<32>::wrap(MULTIHASH_SHA2_256, digest) else {
        unreachable!();
    };
    digest.to_bytes()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_digest_accepts_only_canonical_form() {
        let digest = [0xab; 32];
        let s = encode_digest(&digest);
        assert_eq!(parse_digest(&s).unwrap(), digest);
        assert!(matches!(
            parse_digest(&s.to_uppercase()),
            Err(DigestParseError::NotCanonical)
        ));
        assert!(matches!(
            parse_digest(&"ab".repeat(32)),
            Err(DigestParseError::NotCanonical)
        ));
    }
}
