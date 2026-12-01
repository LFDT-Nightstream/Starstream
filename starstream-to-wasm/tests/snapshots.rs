use std::collections::HashMap;
use std::fmt::Write;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::Path;
use std::process::Command;

use miette::{Diagnostic, GraphicalReportHandler, GraphicalTheme, Report, SourceCode};
use sha2::{Digest, Sha256};
use starstream_compiler::typecheck::TypedModuleContents;
use starstream_compiler::{ModuleGraph, TypecheckOptions, typecheck_modules};
use starstream_runtime::{Contract, ContractLookup};
use starstream_types::{FileSystem, encode_digest};
use wasmprinter::Print;
use wasmtime::component::Component;
use wasmtime::error::Context;

#[path = "../../starstream-runtime/tests/common/mod.rs"]
pub mod common;

use self::common::Ctx;

/// [Print] impl that expands contents of `component-type` custom sections.
struct CustomPrinter<T>(T);

impl<T: Print> Print for CustomPrinter<T> {
    fn write_str(&mut self, s: &str) -> std::io::Result<()> {
        self.0.write_str(s)
    }

    fn print_custom_section(
        &mut self,
        name: &str,
        _binary_offset: u64,
        data: &[u8],
    ) -> std::io::Result<bool> {
        if name == "component-type" {
            let mut wat = String::new();
            wasmprinter::Config::new()
                .print(data, &mut wasmprinter::PrintFmtWrite(&mut wat))
                .unwrap();
            self.write_str("\n  (@custom \"component-type\"")?;
            for line in wat.split('\n') {
                if !line.is_empty() {
                    self.write_str("\n    ")?;
                    self.write_str(line)?;
                }
            }
            self.write_str("\n  )")?;
            Ok(true)
        } else {
            Ok(false)
        }
    }
}

fn try_paths<F: Fn(&Path, &mut String)>(pattern: &str, func: F) {
    let mut panicked = Vec::new();
    let closure = |path: &Path| {
        let mut output = String::new();

        match catch_unwind(AssertUnwindSafe(|| {
            func(path, &mut output);
        })) {
            Ok(()) => {}
            Err(e) => {
                eprintln!(
                    "==== Partial output for {path:?} ====\n{output}==== End partial output for {path:?} ===="
                );
                panicked.push((path.to_owned(), e));
            }
        }
    };

    insta::glob!(pattern, closure);

    if !panicked.is_empty() {
        let mut message = String::new();
        writeln!(message, "==== {} snapshots panicked ====", panicked.len()).unwrap();
        for (path, error) in panicked {
            writeln!(message, "---- {path:?}").unwrap();
            format_panic(&mut message, &error);
        }
        writeln!(
            message,
            "==== See above for backtraces and partial output ===="
        )
        .unwrap();
        panic!("{}", message);
    }
}

fn print_diagnostic<S, E>(output: &mut String, source: S, error: E)
where
    S: SourceCode + 'static,
    E: Diagnostic + Send + Sync + 'static,
{
    let report = Report::new(error).with_source_code(source);
    GraphicalReportHandler::new_themed(GraphicalTheme::none())
        .render_report(output, report.as_ref())
        .expect("failed to render diagnostic");
}

fn wit(component_wasm: &[u8]) -> impl std::fmt::Display {
    let decoded = wit_component::decode(component_wasm).unwrap();
    let mut printer = wit_component::WitPrinter::default();
    printer.emit_docs(true);
    let ids = decoded
        .resolve()
        .packages
        .iter()
        .map(|(id, _)| id)
        .filter(|id| *id != decoded.package())
        .collect::<Vec<_>>();
    printer
        .print(decoded.resolve(), decoded.package(), &ids)
        .unwrap();
    printer.output
}

#[test]
fn inputs() {
    build_wasm_examples();

    try_paths("inputs/*.star", |path, output| {
        writeln!(output, "==== AST ====").unwrap();

        let mut fs = FileSystem::default();
        match ModuleGraph::from_entry(&mut fs, path) {
            Err(errors) => {
                for error in errors {
                    GraphicalReportHandler::new_themed(GraphicalTheme::none())
                        .render_report(output, &error)
                        .expect("failed to render diagnostic");
                }
            }
            Ok((graph, module_id)) => {
                let source = graph.module(module_id).source.clone();
                let parse_output = starstream_compiler::parse_program(&source);
                let comments = parse_output.comment_map();
                let program = match &graph.module(module_id).contents {
                    starstream_compiler::module_graph::ModuleContents::Starstream(program) => {
                        program
                    }
                    _ => unreachable!(),
                };

                writeln!(output, "{program:#?}\n").unwrap();

                let formatted_source =
                    starstream_compiler::formatter::program(program, &source, &comments)
                        .expect("formatter error");
                assert!(
                    *source == formatted_source,
                    "Formatted source differs from original, replace with:\n----\n{formatted_source}\n----"
                );

                match starstream_compiler::typecheck_modules(
                    &graph,
                    TypecheckOptions {
                        capture_traces: true,
                    },
                ) {
                    Err(failure) => {
                        if !failure.warnings.is_empty() {
                            writeln!(output, "==== Type warnings ====").unwrap();
                            for (_, warning) in failure.warnings {
                                print_diagnostic(output, source.clone(), warning);
                            }
                        }
                        writeln!(output, "==== Type error ====").unwrap();
                        for (_, error) in failure.errors {
                            print_diagnostic(output, source.clone(), error);
                        }
                    }
                    Ok(mut success) => {
                        if !success.warnings.is_empty() {
                            writeln!(output, "==== Type warnings ====").unwrap();
                            for (_, warning) in success.warnings.drain(..) {
                                print_diagnostic(output, source.clone(), warning);
                            }
                        }
                        writeln!(
                            output,
                            "==== Inference trace ====\n{}",
                            success.display_traces()
                        )
                        .unwrap();
                        writeln!(
                            output,
                            "==== Typed AST ====\n{:#?}\n",
                            match &success.module(module_id).contents {
                                TypedModuleContents::Starstream(program) => program,
                                _ => unreachable!(),
                            }
                        )
                        .unwrap();
                        let compile_result =
                            starstream_to_wasm::compile_contract(&success, module_id);
                        writeln!(output, "==== Core WebAssembly ====").unwrap();
                        for error in &compile_result.errors {
                            print_diagnostic(output, source.clone(), error.clone());
                        }
                        if let Some(wasm) = &compile_result.wasm {
                            wasmprinter::Config::new()
                                .fold_instructions(true)
                                .print(
                                    wasm,
                                    &mut CustomPrinter(wasmprinter::PrintFmtWrite(&mut *output)),
                                )
                                .unwrap();
                            writeln!(output).unwrap();

                            // Componentize and then extract WIT from the final component.
                            // Not printing component Wasm because it's mostly core Wasm but inside-out.
                            writeln!(output, "==== WIT ====").unwrap();
                            let component_wasm = compile_result.to_component().unwrap();
                            writeln!(output, "{}", wit(&component_wasm)).unwrap();

                            run_tests(output, &engine(), &component_wasm, &mut Imports::default());
                        }
                    }
                }
            }
        }

        insta::with_settings!({
            omit_expression => true,
            prepend_module_to_snapshot => false,
        }, {
            insta::assert_snapshot!(output);
        });
    });
}

#[test]
fn multifile() {
    try_paths("multifile/*", |path, output| {
        let mut fs = FileSystem::new();
        writeln!(output, "==== Workspace ====").unwrap();
        match ModuleGraph::from_workspace(&mut fs, path) {
            Err(errors) => {
                for err in errors {
                    writeln!(output, "{err}").unwrap();
                }
            }
            Ok(graph) => {
                writeln!(output, "{:#?}", graph).unwrap();
                assert!(!graph.contract_entries().is_empty());

                match typecheck_modules(&graph, Default::default()) {
                    Err(failure) => {
                        if !failure.warnings.is_empty() {
                            writeln!(output, "==== Type warnings ====").unwrap();
                            for (module, warning) in failure.warnings {
                                print_diagnostic(output, graph.source(module), warning);
                            }
                        }
                        writeln!(output, "==== Type error ====").unwrap();
                        for (module, error) in failure.errors {
                            print_diagnostic(output, graph.source(module), error);
                        }
                    }
                    Ok(mut typed) => {
                        if !typed.warnings.is_empty() {
                            writeln!(output, "==== Type warnings ====").unwrap();
                            for (module, warning) in typed.warnings.drain(..) {
                                print_diagnostic(output, graph.source(module), warning);
                            }
                        }

                        let engine = engine();
                        let mut contracts = Imports::default();

                        for entry_id in typed.contract_entries() {
                            let entry_module = typed.module(entry_id);
                            writeln!(
                                output,
                                "==== {} ====",
                                entry_module.abs_path.file_name().unwrap().display()
                            )
                            .unwrap();

                            let mut compile_result =
                                starstream_to_wasm::compile_contract(&typed, entry_id);
                            for error in compile_result.errors.drain(..) {
                                let module = error.module.unwrap_or(entry_id);
                                print_diagnostic(output, graph.source(module), error);
                            }

                            if compile_result.wasm.is_some() {
                                let component_wasm = compile_result.to_component().unwrap();
                                writeln!(output, "{}", wit(&component_wasm)).unwrap();

                                run_tests(output, &engine, &component_wasm, &mut contracts);
                            }
                        }
                    }
                }
            }
        }

        // Errors and diagnostics name files by absolute path.
        let pwd = std::env::current_dir().unwrap();
        *output = output.replace(&*pwd.to_string_lossy(), "$PWD");

        insta::with_settings!({
            omit_expression => true,
            prepend_module_to_snapshot => false,
        }, {
            insta::assert_snapshot!(output);
        });
    });
}

fn engine() -> wasmtime::Engine {
    let mut engine_config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut engine_config);
    wasmtime::Engine::new(&engine_config).expect("failed to create wasmtime Engine")
}

fn run_tests(
    output: &mut String,
    engine: &wasmtime::Engine,
    component_wasm: &[u8],
    contracts: &mut Imports,
) {
    let component = Component::new(engine, component_wasm).expect("failed to load component");
    let ty = component.component_type();

    let mut tests = Vec::new();
    for (name, value) in ty.exports(engine) {
        if let Some(external) = value.external_id
            && let Some(description) = external.strip_prefix("starstream:test:")
        {
            tests.push((name, description));
        }
    }

    let external_id = encode_digest(&Sha256::digest(component_wasm).into());
    let contract = Contract::<Ctx>::new(&component, Some(&external_id), &*contracts)
        .expect("failed to create contract");

    let rt = tokio::runtime::Runtime::new().unwrap();
    for (name, description) in tests {
        let description = if description.is_empty() {
            name
        } else {
            description
        };
        writeln!(output, "==== Test: {description} ====").unwrap();
        match catch_unwind(AssertUnwindSafe(|| {
            rt.block_on(async {
                // For now, load tests like coordination scripts.
                let script = contract
                    .get_coordination_script(name)
                    .expect("test is not a valid coordination script");

                let mut store = wasmtime::Store::new(engine, Ctx::default());

                let instance = contract.instantiate(&mut store).await.expect("instantiate");
                instance
                    .call_coordination_script(&mut store, &script, &[], &mut [])
                    .await
                    .expect("call_coordination_script");

                let ctx = store.into_data();
                writeln!(output, "events: {:#?}", ctx.events).unwrap();
                let outputs = ctx
                    .outputs
                    .iter()
                    .map(|u| u.context().lock())
                    .collect::<Vec<_>>();
                writeln!(output, "outputs: {:#?}", outputs).unwrap();
            });
        })) {
            Ok(()) => {}
            Err(err) => {
                output.push_str("panic: ");
                format_panic(output, &err);
            }
        }
        writeln!(output).unwrap();
    }

    contracts.0.insert(external_id, contract);
}

fn format_panic(output: &mut String, error: &Box<dyn std::any::Any + Send + 'static>) {
    if let Some(str) = error.downcast_ref::<String>() {
        if let Some((before, _)) = str.split_once("Stack backtrace:") {
            // Truncate anyhow stack traces for the summary.
            writeln!(output, "{}", before.trim()).unwrap();
        } else {
            writeln!(output, "{}", str.trim()).unwrap();
        }
    } else if let Some(str) = error.downcast_ref::<&'static str>() {
        writeln!(output, "{}", str.trim()).unwrap();
    }
}

fn build_wasm_examples() {
    assert!(
        Command::new(env!("CARGO"))
            .args([
                "build",
                "-p",
                "sha256lib",
                "--target",
                "wasm32-unknown-unknown",
                "--release",
            ])
            .status()
            .unwrap()
            .success()
    );
}

#[derive(Default)]
struct Imports(HashMap<String, Contract<Ctx>>);

impl ContractLookup<Ctx> for &Imports {
    fn get_contract(&self, external_id: &str) -> wasmtime::Result<Contract<Ctx>> {
        let contract = self.0.get(external_id).with_context(|| {
            format!(
                "contract `{external_id}` not found (know {len} contracts)",
                len = self.0.len()
            )
        })?;
        Ok(contract.clone())
    }
}
