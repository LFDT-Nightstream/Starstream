use anyhow::Context;
use minicbor::{Decode, Encode};
use pgl_runs::{Fq, live::RunClaim};
#[derive(Clone, Encode, Decode)]
pub(super) struct EncodedRun {
    #[n(0)]
    steps: u32,
    #[n(1)]
    segments: u64,
    #[n(2)]
    z0: [u64; 4],
    #[n(3)]
    zn: [u64; 4],
    #[n(4)]
    final_state: Vec<u64>,
    #[n(5)]
    final_words: Vec<u64>,
}

impl From<&RunClaim> for EncodedRun {
    fn from(run: &RunClaim) -> Self {
        Self {
            steps: run.steps,
            segments: run.segments,
            z0: run.z0.map(Fq::get),
            zn: run.zn.map(Fq::get),
            final_state: run.final_state.iter().copied().map(Fq::get).collect(),
            final_words: run.final_words.iter().copied().map(Fq::get).collect(),
        }
    }
}

impl EncodedRun {
    pub(super) fn decode(self) -> anyhow::Result<RunClaim> {
        let words = |words: Vec<u64>| {
            words
                .into_iter()
                .map(|word| Fq::from_canonical(word).context("noncanonical PGL field word"))
                .collect::<anyhow::Result<Vec<_>>>()
        };
        Ok(RunClaim {
            steps: self.steps,
            segments: self.segments,
            z0: words(self.z0.to_vec())?.try_into().unwrap(),
            zn: words(self.zn.to_vec())?.try_into().unwrap(),
            final_state: words(self.final_state)?,
            final_words: words(self.final_words)?
                .try_into()
                .map_err(|_| anyhow::anyhow!("wrong PGL carry width"))?,
        })
    }
}
