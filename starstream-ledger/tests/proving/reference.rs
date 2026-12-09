//! Records SHA-256 digests of what one live `authorized_amount.create()` gives the PGL prover
//! under the Small and Automatic WASM profiles: the circuit templates, the captured segments, the
//! run claims, and the transaction statement, roots and commitment. The recorder reads only
//! `pgl_runs` and Starstream types, so it runs unchanged before and after the front end
//! leaves the old Nightstream crates (ProtogaLattice `crates/DESIGN.md`, "The Starstream front
//! end without the old Nightstream crates", unit 1).
//!
//! Each digest hashes little-endian `u64` words: canonical field words, integers, booleans as
//! 0 or 1, and a count before each sequence and string.

use starstream_proving_runtime::CoroutineId as Coroutine;
use starstream_proving_runtime::pgl_runs::live::RunClaim;
use starstream_proving_runtime::pgl_runs::{Form, Fq, Segment};

use super::*;

#[derive(Default)]
struct Words(Sha256);

impl Words {
    fn word(&mut self, word: u64) -> &mut Self {
        self.0.update(word.to_le_bytes());
        self
    }

    fn count(&mut self, count: usize) -> &mut Self {
        self.word(count as u64)
    }

    fn words<T: Copy + Into<u64>>(&mut self, words: &[T]) -> &mut Self {
        self.count(words.len());
        words.iter().fold(self, |w, &word| w.word(word.into()))
    }

    fn fq(&mut self, words: &[Fq]) -> &mut Self {
        self.count(words.len());
        words.iter().fold(self, |w, word| w.word(word.get()))
    }

    fn text(&mut self, text: &str) -> &mut Self {
        self.count(text.len());
        self.0.update(text.as_bytes());
        self
    }

    fn form(&mut self, form: &Form) -> &mut Self {
        self.count(form.terms.len());
        for &(variable, coefficient) in &form.terms {
            self.word(variable.into()).word(coefficient.get());
        }
        self.word(form.constant.get())
    }
}

#[derive(Default)]
struct Reference(BTreeMap<String, String>);

impl Reference {
    fn put(&mut self, key: String, write: impl FnOnce(&mut Words)) {
        let mut words = Words::default();
        write(&mut words);
        self.0.insert(key, format!("{:x}", words.0.finalize()));
    }

    fn segment(&mut self, at: &str, s: &Segment) {
        self.put(format!("{at}.position"), |w| {
            w.text(&s.name).count(s.index).count(s.segments);
        });
        self.put(format!("{at}.circuit"), |w| {
            w.count(s.circuit_rows)
                .count(s.variables)
                .count(s.rows.len());
            for row in &s.rows {
                w.form(&row.a).form(&row.b).form(&row.c);
            }
            w.words(&s.declared_boolean);
        });
        self.put(format!("{at}.layout"), |w| {
            for range in [&s.app_in, &s.app_out, &s.app_aux, &s.op_slots] {
                w.word(range.start.into()).word(range.end.into());
            }
            w.count(s.state.len());
            for name in &s.state {
                w.text(name);
            }
            let g = &s.geometry;
            w.count(s.op_words)
                .words(&s.op_fields.map(|field| field as u64))
                .words(&[g.r, g.mu, g.w_ts, g.b_ops, g.b_scan, g.n, g.s_max].map(|x| x as u64));
        });
        self.put(format!("{at}.boundary"), |w| {
            w.fq(&s.carry_in)
                .fq(&s.carry_out)
                .fq(&s.state_in)
                .fq(&s.state_out);
        });
        self.put(format!("{at}.witness"), |w| {
            w.count(s.steps.len());
            for z in &s.steps {
                w.fq(z);
            }
        });
        self.put(format!("{at}.trace"), |w| {
            w.count(s.trace.len());
            for step in &s.trace {
                w.count(step.ops.len());
                for op in &step.ops {
                    w.words(&[
                        op.pad.into(),
                        op.is_write.into(),
                        op.is_ram.into(),
                        op.addr,
                        op.vr,
                        op.vw,
                        op.rt,
                    ]);
                }
                for slots in [&step.initial, &step.final_] {
                    w.count(slots.len());
                    for slot in slots {
                        w.word(slot.value).word(slot.stamp);
                    }
                }
            }
        });
        self.put(format!("{at}.images"), |w| {
            w.words(&s.rom).words(&s.ram);
        });
        let statement = &s.statement;
        self.put(format!("{at}.statement"), |w| {
            w.word(statement.steps)
                .word(statement.segments)
                .word(statement.final_ts)
                .fq(&statement.final_root);
        });
    }

    fn claim(&mut self, at: &str, claim: &RunClaim) {
        self.put(format!("{at}.counts"), |w| {
            w.word(claim.steps.into()).word(claim.segments);
        });
        self.put(format!("{at}.z0"), |w| {
            w.fq(&claim.z0);
        });
        self.put(format!("{at}.zn"), |w| {
            w.fq(&claim.zn);
        });
        self.put(format!("{at}.final_state"), |w| {
            w.fq(&claim.final_state);
        });
        self.put(format!("{at}.final_words"), |w| {
            w.fq(&claim.final_words);
        });
    }

    fn transaction(
        &mut self,
        at: &str,
        statement: &TransactionStatement,
        roots: &BTreeMap<u32, [u64; 4]>,
        commitment: [u64; 4],
    ) {
        self.put(format!("{at}.statement"), |w| {
            w.words(&statement.entry.script.0)
                .words(&statement.entry.arguments.0)
                .count(statement.inputs.len());
            for input in &statement.inputs {
                w.words(&input.storage.0).count(input.methods.len());
                for method in &input.methods {
                    w.words(&method.0);
                }
            }
            w.count(statement.outputs.len());
            for output in &statement.outputs {
                w.word(output.utxo.into())
                    .words(&output.storage.0)
                    .count(output.methods.len());
                for method in &output.methods {
                    w.words(&method.0);
                }
            }
        });
        self.put(format!("{at}.roots"), |w| {
            w.count(roots.len());
            for (&coroutine, root) in roots {
                w.word(coroutine.into()).words(root);
            }
        });
        self.put(format!("{at}.commitment"), |w| {
            w.words(&commitment);
        });
    }

    fn json(&self) -> String {
        let lines = self
            .0
            .iter()
            .map(|(key, digest)| format!("  \"{key}\": \"{digest}\""))
            .collect::<Vec<_>>();
        format!("{{\n{}\n}}\n", lines.join(",\n"))
    }
}

fn run_name(coroutine: Coroutine) -> String {
    match coroutine {
        Coroutine::Coord(id) => format!("coord{id}"),
        Coroutine::Utxo(id) => format!("utxo{id}"),
        Coroutine::Token(id) => format!("token{id}"),
    }
}

#[tokio::test]
#[ignore = "requires live circuit packages and the trusted WASM package emitter"]
async fn record_pgl_reference() -> anyhow::Result<()> {
    let started = Instant::now();
    let out = std::env::var_os("PGL_REFERENCE_OUT")
        .context("PGL_REFERENCE_OUT must name the output file")?;
    package("PGL_LIVE_SMALL")?;
    let fixture = CreateFixture::new().await?;
    let mut prover = PglTransactionProver::new(live_packages()?)?;
    prover.configure_wasm_packages(
        package("PGL_LIVE_AUTOMATIC_DIR")?,
        package("PGL_LIVE_MEMORY_EMITTER")?,
    );
    prover.record_inputs();
    let (store, call, _) = fixture.capture().await?;
    let statement = &call.execution.transaction.statement;
    let mut reference = Reference::default();
    for (name, profile) in [
        ("small", WasmProfile::Small),
        ("automatic", WasmProfile::Automatic),
    ] {
        prover.set_wasm_profile(profile)?;
        let proof = prove_pgl(&store, &call.execution, &mut prover, false)?;
        let expected = prepare_verification(&call.programs, proof.circuit_sizes()?)?;
        prover.verify(&proof, &expected, statement)?;
        let inputs = proof
            .inputs
            .as_deref()
            .context("the prover kept no inputs")?;
        ensure!(
            inputs.templates.len() == 2 && proof.runs().len() == inputs.wasm.len() + 1,
            "expected one WASM template, the interleaving template and a claim for each run"
        );
        for (template, segment) in &inputs.templates {
            reference.segment(&format!("{name}.template.{template}"), segment);
        }
        let runs = inputs
            .wasm
            .iter()
            .map(|(coroutine, segments)| (run_name(*coroutine), segments))
            .chain([("interleaving".to_owned(), &inputs.interleaving)]);
        for (index, ((run, segments), claim)) in runs.zip(proof.runs()).enumerate() {
            let at = format!("{name}.run{index}-{run}");
            for (i, segment) in segments.iter().enumerate() {
                reference.segment(&format!("{at}.segment{i}"), segment);
            }
            reference.claim(&format!("{at}.claim"), claim);
        }
        let commitment = proof.commitment(statement)?;
        reference.transaction(
            &format!("{name}.transaction"),
            statement,
            &proof.trace_roots()?,
            commitment,
        );
        eprintln!("PGL_REFERENCE profile={name} commitment={commitment:?}");
    }
    std::fs::write(out, reference.json())?;
    eprintln!("PGL_REFERENCE wall_ns={}", started.elapsed().as_nanos());
    Ok(())
}
