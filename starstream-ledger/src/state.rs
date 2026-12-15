use bytes::{Bytes, BytesMut};
use futures::Stream;
use tokio::io::AsyncRead;
use tokio_util::codec::{Decoder, FramedRead};
use wrpc::{Decode, PackError};

/// Encode a ledger state: the component model value encoding of a
/// `list<list<list<u8>>>` of `blocks` from height 0, each holding its signed
/// envelopes in order.
pub fn encode_state(blocks: &[Vec<Bytes>]) -> Result<Bytes, PackError> {
    let mut state = BytesMut::default();
    wrpc::pack(blocks, &mut state)?;
    Ok(state.freeze())
}

/// Decode the blocks of a ledger state encoded by [`encode_state`] from
/// `state`, one block at a time. Fails on a truncated state and trailing
/// bytes.
pub fn decode_state(state: impl AsyncRead) -> impl Stream<Item = std::io::Result<Vec<Bytes>>> {
    FramedRead::new(state, StateDecoder::default())
}

#[derive(Default)]
struct StateDecoder {
    remaining: Option<u32>,
    block: <Vec<Bytes> as Decode>::Decoder,
}

impl Decoder for StateDecoder {
    type Item = Vec<Bytes>;
    type Error = std::io::Error;

    fn decode(&mut self, src: &mut BytesMut) -> std::io::Result<Option<Self::Item>> {
        let remaining = match self.remaining {
            Some(remaining) => remaining,
            None => {
                let Some(len) = <u32 as Decode>::Decoder::default().decode(src)? else {
                    return Ok(None);
                };
                self.remaining = Some(len);
                len
            }
        };
        if remaining == 0 {
            if src.is_empty() {
                return Ok(None);
            }
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidData,
                "trailing bytes after the last block",
            ));
        }
        let Some(block) = self.block.decode(src)? else {
            return Ok(None);
        };
        self.remaining = Some(remaining.saturating_sub(1));
        Ok(Some(block))
    }

    fn decode_eof(&mut self, src: &mut BytesMut) -> std::io::Result<Option<Self::Item>> {
        match self.decode(src)? {
            Some(block) => Ok(Some(block)),
            None if self.remaining == Some(0) => Ok(None),
            None => Err(std::io::ErrorKind::UnexpectedEof.into()),
        }
    }
}

#[cfg(test)]
mod tests {
    use futures::TryStreamExt as _;

    use super::*;

    #[tokio::test]
    async fn state_round_trips_and_rejects_malformed() {
        let state = encode_state(&[]).unwrap();
        assert_eq!(&state[..], [0]);
        let blocks: Vec<_> = decode_state(&state[..]).try_collect().await.unwrap();
        assert!(blocks.is_empty());

        let blocks = [
            vec![Bytes::from_static(b"a"), Bytes::from_static(b"bc")],
            Vec::default(),
        ];
        let state = encode_state(&blocks).unwrap();
        let decoded: Vec<_> = decode_state(&state[..]).try_collect().await.unwrap();
        assert_eq!(decoded, blocks);

        for state in [
            Bytes::default(),
            state.slice(..state.len().saturating_sub(1)),
            [&state[..], &[0]].concat().into(),
        ] {
            decode_state(&state[..])
                .try_collect::<Vec<_>>()
                .await
                .expect_err("a malformed state must be rejected");
        }
    }
}
