use anyhow::Context;
use pgl_application::{
    application::Affine,
    nebula::{self, live as capture},
};
use pgl_starstream::{Form, Fq, MemoryGeometry, OpSlot, R1csRow, Run, Statement, live::RunStart};

fn geometry(g: &nebula::Geometry) -> MemoryGeometry {
    MemoryGeometry {
        r: g.r,
        mu: g.mu,
        w_ts: g.w_ts,
        b_ops: g.b_ops,
        b_scan: g.b_scan,
        n: g.n,
        s_max: g.s_max,
    }
}

pub fn run_start(
    g: nebula::Geometry,
    program: &nebula::Program,
    words: Vec<u64>,
) -> anyhow::Result<RunStart> {
    let (rom, ram) = capture::program_images(program);
    Ok(RunStart {
        geometry: geometry(&g),
        rom: rom.to_vec(),
        ram: ram.to_vec(),
        initial: words
            .into_iter()
            .map(|word| Fq::from_canonical(word).context("noncanonical initial state"))
            .collect::<anyhow::Result<_>>()?,
    })
}

pub fn template(
    g: &nebula::Geometry,
    circuit: capture::Circuit,
    rom: &[u32],
) -> anyhow::Result<Run> {
    let width = |range: std::ops::Range<usize>| -> anyhow::Result<std::ops::Range<u32>> {
        Ok(u32::try_from(range.start)?..u32::try_from(range.end)?)
    };
    let form = |affine: Affine| -> anyhow::Result<Form> {
        let terms = affine
            .terms()
            .iter()
            .map(|(variable, coefficient)| Ok((u32::try_from(variable.index())?, *coefficient)))
            .collect::<anyhow::Result<Vec<_>>>()?;
        Ok(Form::new(terms, affine.constant_term()))
    };
    let rows = circuit
        .rows
        .into_iter()
        .map(|[a, b, c]| {
            Ok(R1csRow {
                a: form(a)?,
                b: form(b)?,
                c: form(c)?,
            })
        })
        .collect::<anyhow::Result<Vec<_>>>()?;
    Ok(Run {
        name: String::new(),
        circuit_rows: rows.len(),
        variables: circuit.variables,
        rows,
        app_in: width(circuit.app_in)?,
        app_out: width(circuit.app_out)?,
        app_aux: width(circuit.app_aux)?,
        op_slots: width(circuit.op_slots)?,
        state: circuit.state,
        declared_boolean: circuit.declared_boolean,
        steps: vec![],
        geometry: geometry(g),
        op_words: circuit.op_words,
        op_fields: circuit.op_fields,
        ops: vec![],
        rom: rom.to_vec(),
        ram: vec![],
        statement: Statement {
            steps: 0,
            final_ts: 0,
            final_root: [Fq::ZERO; 4],
        },
    })
}

pub fn fill(run: &mut Run, steps: Vec<capture::Step>) {
    run.statement.steps = steps.len() as u64;
    (run.steps, run.ops) = steps
        .into_iter()
        .map(|step| {
            (
                step.values,
                step.ops
                    .into_iter()
                    .map(|[pad, write, ram, addr, vr, vw, rt, _]| OpSlot {
                        pad: pad == 1,
                        is_write: write == 1,
                        is_ram: ram == 1,
                        addr,
                        vr,
                        vw,
                        rt,
                    })
                    .collect(),
            )
        })
        .unzip();
}
