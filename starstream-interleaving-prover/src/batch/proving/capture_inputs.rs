use anyhow::Context;
use pgl_application::{
    application::Affine,
    nebula::{self, live as capture},
};
use pgl_runs::{
    Form, Fq, MemoryGeometry, MemoryPlan, OpSlot, R1csRow, ScanSlot, Segment, Statement, StepTrace,
    live::RunStart,
};

pub fn geometry(g: &nebula::Geometry) -> MemoryGeometry {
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
        plan: MemoryPlan::new(geometry(&g), rom.to_vec(), ram.to_vec())
            .map_err(|error| anyhow::anyhow!("invalid PGL memory plan: {error:?}"))?,
        initial: words
            .into_iter()
            .map(|word| Fq::from_canonical(word).context("noncanonical initial state"))
            .collect::<anyhow::Result<_>>()?,
    })
}

pub fn template(g: &nebula::Geometry, circuit: capture::Circuit) -> anyhow::Result<Segment> {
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
    Ok(Segment {
        name: String::new(),
        index: 0,
        segments: 0,
        carry_in: vec![],
        carry_out: vec![],
        state_in: [Fq::ZERO; 4],
        state_out: [Fq::ZERO; 4],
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
        trace: vec![],
        rom: vec![],
        ram: vec![],
        statement: Statement {
            steps: 0,
            segments: 0,
            final_ts: 0,
            final_root: [Fq::ZERO; 4],
        },
    })
}

pub fn segments(
    template: &Segment,
    g: &nebula::Geometry,
    program: &nebula::Program,
    source: Vec<Vec<capture::Step>>,
    statement: capture::Statement,
) -> anyhow::Result<Vec<Segment>> {
    let (rom, ram) = capture::program_images(program);
    let statement = Statement {
        steps: statement.steps,
        segments: statement.segments,
        final_ts: statement.final_ts,
        final_root: statement.final_root,
    };
    let segments = source.len();
    source
        .into_iter()
        .enumerate()
        .map(|(index, steps)| {
            let first = steps.first().context("empty captured segment")?;
            let last = steps.last().expect("first present");
            let carry_in = first.carry_in.clone();
            let carry_out = last.carry_out.clone();
            let state_in = first.state_in;
            let state_out = last.state_out;
            let (steps, trace) = steps
                .into_iter()
                .map(|step| {
                    (
                        step.values,
                        StepTrace {
                            ops: step
                                .ops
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
                            initial: step
                                .initial
                                .into_iter()
                                .map(|[value, stamp]| ScanSlot { value, stamp })
                                .collect(),
                            final_: step
                                .final_
                                .into_iter()
                                .map(|[value, stamp]| ScanSlot { value, stamp })
                                .collect(),
                        },
                    )
                })
                .unzip();
            Ok(Segment {
                name: String::new(),
                index,
                segments,
                carry_in,
                carry_out,
                state_in,
                state_out,
                circuit_rows: template.circuit_rows,
                variables: template.variables,
                rows: vec![],
                app_in: template.app_in.clone(),
                app_out: template.app_out.clone(),
                app_aux: template.app_aux.clone(),
                op_slots: template.op_slots.clone(),
                state: template.state.clone(),
                declared_boolean: vec![],
                steps,
                geometry: geometry(g),
                op_words: template.op_words,
                op_fields: template.op_fields,
                trace,
                rom: rom.to_vec(),
                ram: ram.to_vec(),
                statement: statement.clone(),
            })
        })
        .collect()
}
