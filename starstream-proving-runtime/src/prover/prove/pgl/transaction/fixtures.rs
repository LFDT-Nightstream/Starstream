//! Starstream's exported transactions proved whole by ProtogaLattice's live prover, one joint
//! proof of their runs, and accepted by [`verify`]. Each test then alters what a caller supplies
//! and checks the reason for the refusal. The export is `PGL_STARSTREAM_EXPORT`, its Lean memory
//! packages `PGL_MEMORY_SMALL`, `PGL_MEMORY_MICRO`, `PGL_MEMORY_MEDIUM`, `PGL_MEMORY_LARGE` and
//! `PGL_MEMORY_INTERLEAVING`, and the F′ package `PGL_LIVE_FPRIME`. Run them in release.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::time::Instant;

use pgl_runs::live::{CreateContext, RunClaim, WasmPackage};
use pgl_runs::{Segment, run_segments};
use protogalattice::compress::CompressError;
use protogalattice::{ClaimReject, CompressedReject, HonestRun, state_digest};
use serde_json::Value;

use super::*;

fn fixture(var: &str) -> PathBuf {
    std::env::var_os(var)
        .map(PathBuf::from)
        .unwrap_or_else(|| panic!("{var} must name the fixture directory"))
}

/// A transaction of the export: its statement, roots and commitment from `transaction.json`, and
/// its runs' segments, each WASM run's with its coroutine in proof order, then the interleaving's.
struct Exported {
    statement: TransactionStatement,
    roots: TraceCommitments,
    commitment: [u64; 4],
    wasm: Vec<(CoroutineId, Vec<Segment>)>,
    interleaving: Vec<Segment>,
}

impl Exported {
    fn read(name: &str) -> Self {
        let root = fixture("PGL_STARSTREAM_EXPORT").join(name);
        let text = std::fs::read(root.join("transaction.json")).unwrap();
        let t: Value = serde_json::from_slice(&text).unwrap();
        let statement = serde_json::from_value(t["statement"].clone()).unwrap();
        let roots = serde_json::from_value::<BTreeMap<String, [u64; 4]>>(t["roots"].clone())
            .unwrap()
            .into_iter()
            .map(|(packed, root)| (packed.parse().unwrap(), root))
            .collect();
        let commitment = serde_json::from_value(t["commitment"].clone()).unwrap();
        let mut wasm = Vec::new();
        let mut interleaving = None;
        for run in t["runs"].as_array().unwrap() {
            let segments = segments(&root.join(run["name"].as_str().unwrap()));
            assert_eq!(Some(segments.len() as u64), run["segments"].as_u64());
            match run["packed"].as_u64() {
                Some(packed) => {
                    let packed = u32::try_from(packed).unwrap();
                    wasm.push((CoroutineId::from_packed(packed).unwrap(), segments));
                }
                None => assert!(interleaving.replace(segments).is_none()),
            }
        }
        Self {
            statement,
            roots,
            commitment,
            wasm,
            interleaving: interleaving.expect("an interleaving run"),
        }
    }

    fn runs(&self) -> Vec<Vec<Segment>> {
        self.wasm.iter().map(|(_, run)| run.clone()).collect()
    }

    fn starts(&self) -> Vec<(CoroutineId, RunStart)> {
        let start = |(coroutine, run): &(CoroutineId, Vec<Segment>)| (*coroutine, start(&run[0]));
        self.wasm.iter().map(start).collect()
    }
}

fn segments(dir: &Path) -> Vec<Segment> {
    run_segments(dir)
        .unwrap()
        .iter()
        .map(|path| Segment::read(path).unwrap())
        .collect()
}

/// The first `count` segments of `run` as a run of their own: its statement's counts and final
/// timestamp are the prefix's, the timestamp the honest prover's carry after it. A prefix of a
/// valid run is a valid run.
fn prefix(run: &[Segment], count: usize) -> Vec<Segment> {
    let first = &run[0];
    let initial = &first.steps[0][first.app_in.start as usize..first.app_in.end as usize];
    let (mut honest, _) = HonestRun::<Fq>::start_with_state(&first.plan().unwrap(), initial);
    let mut prefix = run[..count].to_vec();
    for segment in &prefix {
        segment
            .memory_words(&mut honest, segment.geometry.n)
            .unwrap();
    }
    let final_ts = honest.carry()[2].get();
    for segment in &mut prefix {
        segment.segments = count;
        segment.statement.segments = count as u64;
        segment.statement.steps = (count * segment.geometry.n) as u64;
        segment.statement.final_ts = final_ts;
    }
    prefix
}

fn start(segment: &Segment) -> RunStart {
    let columns = segment.app_in.start as usize..segment.app_in.end as usize;
    RunStart {
        plan: segment.plan().unwrap(),
        initial: segment.steps[0][columns].to_vec(),
    }
}

/// The context for the WASM size `size`, whose package `var` names, and the interleaving, on
/// the first runs of `tx`.
fn context(tx: &Exported, size: &str, var: &str) -> CreateContext {
    let wasm = fixture(var);
    let packages = [WasmPackage {
        name: size,
        dir: &wasm,
        template: &tx.wasm[0].1[0],
    }];
    let t = Instant::now();
    let context = CreateContext::load_sizes(
        &fixture("PGL_LIVE_FPRIME"),
        &packages,
        &fixture("PGL_MEMORY_INTERLEAVING"),
        &tx.interleaving[0],
    )
    .unwrap();
    println!(
        "{size}: setup {:.1} s (measured)",
        t.elapsed().as_secs_f64()
    );
    context
}

fn prove(context: &CreateContext, wasm: &[Vec<Segment>], interleaving: &[Segment]) -> LiveProof {
    let t = Instant::now();
    let proof = context.prove(wasm, interleaving, false).unwrap();
    let segments: Vec<u64> = proof.runs.iter().map(|run| run.segments).collect();
    println!(
        "proof of runs of {segments:?} segments: {:.1} s, {} bytes (measured)",
        t.elapsed().as_secs_f64(),
        proof.joint.len()
    );
    proof
}

/// The proof with run `run`'s claim changed by `change`.
fn altered(proof: &LiveProof, run: usize, change: impl FnOnce(&mut RunClaim)) -> LiveProof {
    let mut altered = proof.clone();
    change(&mut altered.runs[run]);
    altered
}

/// Every digest a caller controls recomputed for the claim's final state: its `z_n`.
fn rehash(claim: &mut RunClaim) {
    claim.zn = state_digest(&claim.final_state, &claim.final_words);
}

fn word(segment: &Segment, name: &str) -> usize {
    segment.state.iter().position(|n| n == name).unwrap()
}

fn refused_claim(run: usize, reject: ClaimReject) -> impl Fn(&VerifyError) -> bool {
    move |error| matches!(error, VerifyError::Proof(LiveError::Claim { run: r, reject: why }) if *r == run && *why == reject)
}

fn refused_argument(error: &VerifyError) -> bool {
    matches!(
        error,
        VerifyError::Proof(LiveError::Proof(CompressedReject::Argument(
            CompressError::Rejected(_)
        )))
    )
}

fn refused_rule(reject: TransactionReject) -> impl Fn(&VerifyError) -> bool {
    move |error| matches!(error, VerifyError::Transaction(why) if *why == reject)
}

struct Verifier<'a> {
    context: &'a CreateContext,
    statement: &'a TransactionStatement,
    methods: usize,
    wasm: Vec<(CoroutineId, RunStart)>,
    interleaving: RunStart,
}

impl<'a> Verifier<'a> {
    /// The verifier of `tx` at the export's interleaving start, whose method dictionary length
    /// the start carries.
    fn new(tx: &'a Exported, context: &'a CreateContext) -> Self {
        let interleaving = start(&tx.interleaving[0]);
        let dictionary = word(&tx.interleaving[0], "COL_METHOD_DICTIONARY_LEN");
        Self {
            context,
            statement: &tx.statement,
            methods: interleaving.initial[dictionary].get() as usize,
            wasm: tx.starts(),
            interleaving,
        }
    }

    fn verify(&self, proof: &LiveProof) -> Result<VerifyTimings, VerifyError> {
        self.verify_under(self.statement, &self.wasm, proof)
    }

    fn verify_under(
        &self,
        statement: &TransactionStatement,
        wasm: &[(CoroutineId, RunStart)],
        proof: &LiveProof,
    ) -> Result<VerifyTimings, VerifyError> {
        let verifier = self.context.verifier();
        verify(
            verifier,
            statement,
            self.methods,
            wasm,
            &self.interleaving,
            proof,
        )
    }

    fn refuses(&self, proof: &LiveProof, why: impl Fn(&VerifyError) -> bool, what: &str) {
        self.refuses_under(self.statement, &self.wasm, proof, why, what);
    }

    fn refuses_under(
        &self,
        statement: &TransactionStatement,
        wasm: &[(CoroutineId, RunStart)],
        proof: &LiveProof,
        why: impl Fn(&VerifyError) -> bool,
        what: &str,
    ) {
        match self.verify_under(statement, wasm, proof) {
            Err(error) if why(&error) => println!("refused, {what}: {error}"),
            other => panic!("{what}: {other:?}"),
        }
    }
}

/// The transaction proved whole and accepted: each WASM run's final `comm_chain` is the export's
/// root of its coroutine, and the interleaving's final IO words the export's commitment, which
/// Starstream's `transaction_commitment` recomputes. Then the alterations of a root, run `0`'s,
/// that every transaction's verifier refuses: the root alone, the root with its run's `z_n`
/// recomputed, and the root with the interleaving's IO words and both runs' `z_n` recomputed.
fn accepted<'a>(tx: &'a Exported, context: &'a CreateContext, proof: &LiveProof) -> Verifier<'a> {
    let verifier = Verifier::new(tx, context);
    let t = Instant::now();
    verifier.verify(proof).unwrap();
    println!("verified in {:.3} s (measured)", t.elapsed().as_secs_f64());

    let il = proof.runs.len() - 1;
    for (run, (coroutine, segments)) in tx.wasm.iter().enumerate() {
        let k = word(&segments[0], "COL_COMM_CHAIN[0]");
        let root: Vec<u64> = proof.runs[run].final_state[k..k + 4]
            .iter()
            .map(|w| w.get())
            .collect();
        assert_eq!(root, tx.roots[&coroutine.encoded()], "{coroutine:?}'s root");
    }
    assert_eq!(tx.roots.len(), tx.wasm.len(), "a root a WASM run");
    let io = word(&tx.interleaving[0], "COL_IO[0]");
    let words: Vec<u64> = proof.runs[il].final_state[io..io + 4]
        .iter()
        .map(|w| w.get())
        .collect();
    assert_eq!(words, tx.commitment, "the interleaving's IO words");
    assert_eq!(
        transaction_commitment(&tx.statement, &tx.roots).unwrap(),
        tx.commitment,
        "Starstream's commitment of the exported statement and roots"
    );

    let root = word(&tx.wasm[0].1[0], "COL_COMM_CHAIN[0]");
    let changed = altered(proof, 0, |claim| claim.final_state[root] += Fq::ONE);
    verifier.refuses(
        &changed,
        refused_claim(0, ClaimReject::Final),
        "a root changed",
    );
    let changed = altered(&changed, 0, rehash);
    verifier.refuses(
        &changed,
        refused_argument,
        "a root changed, its z_n recomputed",
    );
    let mut roots = tx.roots.clone();
    roots.get_mut(&tx.wasm[0].0.encoded()).unwrap()[0] = changed.runs[0].final_state[root].get();
    let commitment = transaction_commitment(&tx.statement, &roots).unwrap();
    let changed = altered(&changed, il, |claim| {
        for (i, word) in commitment.into_iter().enumerate() {
            claim.final_state[io + i] = Fq::reduce(word);
        }
        rehash(claim);
    });
    verifier.refuses(
        &changed,
        refused_argument,
        "a root changed, the commitment and both z_n recomputed",
    );
    verifier
}

/// The create transaction whole, as Starstream's ledger test
/// `authorized_amount_transactions_prove_and_verify` proves it: `Coord(1)` and `Utxo(0)` on the
/// Small circuit and the interleaving on its own, a segment each, in one joint proof. Refused,
/// each with its reason: another transaction's statement, the spend's valid proof under the
/// create's statement, the spend's interleaving claim in the create's place, a changed
/// statement with and without the hashes it feeds recomputed, a changed commitment, changed
/// claims, the coroutines swapped, the runs in another order, and two runs of one coroutine.
#[test]
#[ignore = "a setup and two joint proofs at 2^19 elements on the export (PGL_STARSTREAM_EXPORT), the Small and interleaving packages (PGL_MEMORY_SMALL, PGL_MEMORY_INTERLEAVING) and F′ (PGL_LIVE_FPRIME): run in release"]
fn create() {
    let tx = Exported::read("create");
    assert_eq!(
        tx.wasm.iter().map(|(c, _)| *c).collect::<Vec<_>>(),
        [CoroutineId::Coord(1), CoroutineId::Utxo(0)],
        "the proof's order"
    );
    let context = context(&tx, "small", "PGL_MEMORY_SMALL");
    let proof = prove(&context, &tx.runs(), &tx.interleaving);
    let verifier = accepted(&tx, &context, &proof);
    let spend = Exported::read("spend");
    verifier.refuses_under(
        &spend.statement,
        &verifier.wasm,
        &proof,
        refused_rule(TransactionReject::Commitment),
        "the spend's statement",
    );

    let spend_proof = prove(&context, &spend.runs(), &spend.interleaving);
    let spend_verifier = Verifier::new(&spend, &context);
    spend_verifier.verify(&spend_proof).unwrap();
    spend_verifier.refuses_under(
        &tx.statement,
        &spend_verifier.wasm,
        &spend_proof,
        refused_rule(TransactionReject::Commitment),
        "the spend's proof under the create's statement",
    );
    let mut foreign = proof.clone();
    foreign.runs[2] = spend_proof.runs[2].clone();
    verifier.refuses(
        &foreign,
        refused_claim(2, ClaimReject::Start),
        "the spend's interleaving claim",
    );

    let mut changed = tx.statement.clone();
    changed.outputs[0].storage.0[0] ^= 1;
    verifier.refuses_under(
        &changed,
        &verifier.wasm,
        &proof,
        refused_rule(TransactionReject::Commitment),
        "a changed statement",
    );
    let io = word(&tx.interleaving[0], "COL_IO[0]");
    let commitment = transaction_commitment(&changed, &tx.roots).unwrap();
    let recommitted = altered(&proof, 2, |claim| {
        for (i, word) in commitment.into_iter().enumerate() {
            claim.final_state[io + i] = Fq::reduce(word);
        }
        rehash(claim);
    });
    verifier.refuses_under(
        &changed,
        &verifier.wasm,
        &recommitted,
        refused_argument,
        "a changed statement, its commitment and the interleaving's z_n recomputed",
    );
    let io_changed = altered(&proof, 2, |claim| claim.final_state[io] += Fq::ONE);
    verifier.refuses(
        &io_changed,
        refused_claim(2, ClaimReject::Final),
        "a changed commitment",
    );

    let ts = altered(&proof, 1, |claim| claim.final_words[2] += Fq::ONE);
    verifier.refuses(
        &ts,
        refused_claim(1, ClaimReject::Final),
        "a changed timestamp",
    );
    verifier.refuses(
        &altered(&ts, 1, rehash),
        refused_argument,
        "a changed timestamp, its z_n recomputed",
    );
    let pc = altered(&proof, 0, |claim| claim.final_state[0] += Fq::ONE);
    verifier.refuses(
        &pc,
        refused_claim(0, ClaimReject::Final),
        "a changed final state",
    );
    let steps = altered(&proof, 0, |claim| claim.steps += 1);
    verifier.refuses(
        &steps,
        refused_claim(0, ClaimReject::StepCount),
        "a changed step count",
    );
    let segments = altered(&proof, 1, |claim| claim.segments += 1);
    verifier.refuses(
        &segments,
        refused_claim(1, ClaimReject::StepCount),
        "a changed segment count",
    );

    let [(c1, c1_start), (u0, u0_start)] = <[_; 2]>::try_from(verifier.wasm.clone()).unwrap();
    verifier.refuses_under(
        &tx.statement,
        &[(u0, c1_start.clone()), (c1, u0_start.clone())],
        &proof,
        refused_rule(TransactionReject::Commitment),
        "the coroutines swapped",
    );
    let mut reordered = proof.clone();
    reordered.runs.swap(0, 1);
    verifier.refuses_under(
        &tx.statement,
        &[(u0, u0_start.clone()), (c1, c1_start.clone())],
        &reordered,
        refused_argument,
        "the runs in another order",
    );
    verifier.refuses(
        &reordered,
        refused_claim(0, ClaimReject::Start),
        "the claims in another order",
    );
    verifier.refuses_under(
        &tx.statement,
        &[(c1, c1_start), (c1, u0_start)],
        &proof,
        refused_rule(TransactionReject::Coroutine { run: 1 }),
        "two runs of one coroutine",
    );
}

/// The counter transaction whole: a script that creates a counter UTXO and calls its `add` 36
/// times in a loop (`counter_loop_transaction_prove_and_verify` of the export patch), so
/// `Coord(1)` and `Utxo(0)` run three Small segments each and the interleaving two, in one joint
/// proof. Then the last segments dropped, each run still a valid run and its claim verified:
/// `Utxo(0)`'s last segment, refused as not terminal, and the interleaving's last, refused as not
/// a finished transaction. A proof of the shorter runs does not verify the whole runs.
#[test]
#[ignore = "a setup and three joint proofs of up to eight segments at 2^19 elements on the export (PGL_STARSTREAM_EXPORT), the Small and interleaving packages (PGL_MEMORY_SMALL, PGL_MEMORY_INTERLEAVING) and F′ (PGL_LIVE_FPRIME): run in release"]
fn counter() {
    let tx = Exported::read("counter");
    let context = context(&tx, "small", "PGL_MEMORY_SMALL");
    let proof = prove(&context, &tx.runs(), &tx.interleaving);
    let segments: Vec<u64> = proof.runs.iter().map(|run| run.segments).collect();
    assert_eq!(
        segments,
        [3, 3, 2],
        "Coord(1), Utxo(0) and the interleaving"
    );
    let verifier = accepted(&tx, &context, &proof);

    let mut runs = tx.runs();
    runs[1] = prefix(&runs[1], 2);
    let shorter = prove(&context, &runs, &tx.interleaving);
    verifier.refuses(
        &shorter,
        refused_rule(TransactionReject::Unfinished { run: 1 }),
        "Utxo(0)'s last segment dropped",
    );
    let unfinished = prove(&context, &tx.runs(), &prefix(&tx.interleaving, 1));
    verifier.refuses(
        &unfinished,
        refused_rule(TransactionReject::Finish),
        "the interleaving's last segment dropped",
    );
    let mut whole_claims = shorter.clone();
    whole_claims.runs = proof.runs.clone();
    verifier.refuses(
        &whole_claims,
        refused_argument,
        "the shorter runs' proof for the whole runs",
    );
}

/// The transaction `size` whole: its `Coord(1)` on the `size` circuit and its interleaving, of
/// `segments` in `steps` IVC steps, in one joint proof. It leaves no UTXO, so `Coord(1)`'s root is
/// the only one in the commitment.
fn one_coordinator(size: &str, var: &str, segments: [u64; 2], steps: [u32; 2]) {
    let tx = Exported::read(size);
    let context = context(&tx, size, var);
    let proof = prove(&context, &tx.runs(), &tx.interleaving);
    let claims = proof.runs.iter();
    assert_eq!(
        claims.clone().map(|run| run.segments).collect::<Vec<_>>(),
        segments
    );
    assert_eq!(claims.map(|run| run.steps).collect::<Vec<_>>(), steps);
    assert_eq!(tx.roots.len(), 1, "one root, Coord(1)'s");
    accepted(&tx, &context, &proof);
}

/// A script counting to 51 in a loop (`micro_transaction_prove_and_verify`), `Coord(1)` of three
/// Micro segments.
#[test]
#[ignore = "a setup and a joint proof at 2^19 elements on the export (PGL_STARSTREAM_EXPORT), the Micro and interleaving packages (PGL_MEMORY_MICRO, PGL_MEMORY_INTERLEAVING) and F′ (PGL_LIVE_FPRIME): run in release"]
fn micro() {
    one_coordinator("micro", "PGL_MEMORY_MICRO", [3, 1], [3, 1]);
}

/// The empty script beside 116 additions it never runs (`medium_transaction_prove_and_verify`),
/// `Coord(1)` of one Medium segment of two IVC steps.
#[test]
#[ignore = "a setup and a joint proof at 2^19 elements on the export (PGL_STARSTREAM_EXPORT), the Medium and interleaving packages (PGL_MEMORY_MEDIUM, PGL_MEMORY_INTERLEAVING) and F′ (PGL_LIVE_FPRIME): run in release"]
fn medium() {
    one_coordinator("medium", "PGL_MEMORY_MEDIUM", [1, 1], [2, 1]);
}

/// The empty script beside 244 additions (`large_transaction_prove_and_verify`), `Coord(1)` of
/// one Large segment of four IVC steps.
#[test]
#[ignore = "a setup and a joint proof at 2^19 elements on the export (PGL_STARSTREAM_EXPORT), the Large and interleaving packages (PGL_MEMORY_LARGE, PGL_MEMORY_INTERLEAVING) and F′ (PGL_LIVE_FPRIME): run in release"]
fn large() {
    one_coordinator("large", "PGL_MEMORY_LARGE", [1, 1], [4, 1]);
}
