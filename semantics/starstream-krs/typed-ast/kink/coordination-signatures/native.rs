use anyhow::{Result, ensure};
use serde_json::{Value, json};
use starstream_runtime::{Contract, ScriptValueType};
use std::io::{self, Read};
use wasmtime::component::Component;

#[path = "runtime_common.rs"]
#[allow(dead_code)]
mod common;
use common::{Ctx, ENGINE, NoopContractLookup};

fn shape(ty: &ScriptValueType) -> Value {
    match ty {
        ScriptValueType::Bool => json!("bool"),
        ScriptValueType::S8 => json!("s8"),
        ScriptValueType::U8 => json!("u8"),
        ScriptValueType::S16 => json!("s16"),
        ScriptValueType::U16 => json!("u16"),
        ScriptValueType::S32 => json!("s32"),
        ScriptValueType::U32 => json!("u32"),
        ScriptValueType::S64 => json!("s64"),
        ScriptValueType::U64 => json!("u64"),
        ScriptValueType::Record(fields) => json!({
            "record": fields.iter().map(|(name, ty)| json!([name,shape(ty)])).collect::<Vec<_>>()
        }),
        ScriptValueType::Tuple(members) => {
            json!({"tuple": members.iter().map(shape).collect::<Vec<_>>()})
        }
        ScriptValueType::Variant(cases) => json!({
            "variant": cases.iter().map(|(name, ty)| json!([name,ty.as_ref().map(shape)])).collect::<Vec<_>>()
        }),
        ScriptValueType::Option(inner) => json!({"option": shape(inner)}),
        ScriptValueType::Result { ok, err } => json!({
            "result": {"ok": ok.as_deref().map(shape), "err": err.as_deref().map(shape)}
        }),
        ScriptValueType::Utxo => json!("utxo"),
        ScriptValueType::Token => json!("token"),
    }
}

fn classified(ty: &ScriptValueType) -> Value {
    json!({"type":shape(ty), "hasHandles":ty.has_handles()})
}

fn typecheck(source: &str) -> Result<()> {
    use miette::{Diagnostic, GraphicalReportHandler, GraphicalTheme, NamedSource, Report};
    use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};

    let (program, errors) = parse_program(source).into_output_errors();
    ensure!(errors.is_empty(), "failed to parse program: {errors:?}");
    let Some(program) = program else {
        anyhow::bail!("parser did not produce a program");
    };
    let observed = match typecheck_program(&program, TypecheckOptions::default()) {
        Ok(checked) => {
            json!({"phase":"accepted", "warnings":checked.warnings.len(), "diagnostics":[]})
        }
        Err(failure) => {
            let named =
                NamedSource::new("probe.star", source.to_owned()).with_language("starstream");
            let handler =
                GraphicalReportHandler::new_themed(GraphicalTheme::none()).with_links(false);
            let mut diagnostics = Vec::new();
            for error in failure.errors {
                let code = error.code().map(|code| code.to_string());
                let report = Report::new(error).with_source_code(named.clone());
                let mut rendered = String::new();
                handler.render_report(&mut rendered, report.as_ref())?;
                diagnostics.push(json!({"code":code,"rendered":rendered.trim_end()}));
            }
            json!({"phase":"type-rejected", "diagnostics":diagnostics})
        }
    };
    println!("{}", observed);
    Ok(())
}

fn main() -> Result<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    if std::env::args().nth(1).as_deref() == Some("--typecheck") {
        return typecheck(&source);
    }
    let bytes = common::compile_contract(&source).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let component = Component::from_binary(&ENGINE, &bytes)
        .map_err(|error| anyhow::anyhow!("invalid compiled component: {error:#}"))?;
    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)
        .map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let names = contract.coordination_script_names().collect::<Vec<_>>();
    let requested = std::env::args().skip(1).collect::<Vec<_>>();
    let mut scripts = Vec::new();
    for name in requested {
        ensure!(
            names.contains(&name.as_str()),
            "{name:?} missing from {names:?}"
        );
        let script = contract
            .get_coordination_script(&name)
            .map_err(|error| anyhow::anyhow!("{error:#}"))?;
        let parameters = script
            .ty()
            .params()
            .zip(script.params())
            .map(|((name, _), ty)| json!([name, classified(ty)]))
            .collect::<Vec<_>>();
        let results = script.results().iter().map(classified).collect::<Vec<_>>();
        scripts.push(json!({"name":name,"parameters":parameters,"results":results}));
    }
    println!("{}", json!(scripts));
    Ok(())
}
