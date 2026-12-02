//! Observe native checker and runtime behavior at the resume boundary.

#[allow(dead_code)]
mod common;

use common::{Ctx, ENGINE, NoopContractLookup, compile_contract};
use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};
use starstream_runtime::Contract;
use wasmtime::Store;
use wasmtime::component::{Component, Val};

fn fixture(path: &str) -> String {
    let fixtures = std::env::var("STARSTREAM_RESUME_SCOPE_FIXTURES").unwrap();
    std::fs::read_to_string(std::path::Path::new(&fixtures).join(path)).unwrap()
}

#[test]
fn constructor_resume_reaches_native_component_validation() {
    let source = fixture("typecheck/diagnostics-kink/cases/component/resume-in-constructor.star");
    let (program, errors) = parse_program(&source).into_output_errors();
    assert!(errors.is_empty(), "{errors:?}");
    let checked = typecheck_program(&program.unwrap(), TypecheckOptions::default())
        .expect("the pinned native checker accepts constructor resume");
    let compiled = starstream_to_wasm::compile(&checked.program);
    assert!(compiled.errors.is_empty(), "{:?}", compiled.errors);
    let rejection = compiled
        .to_component()
        .expect_err("constructor resume cannot encode");
    let diagnostic = format!("{rejection:?}");
    assert!(
        diagnostic.contains("ComponentEncoder::encode failed"),
        "{diagnostic}"
    );
    assert!(
        diagnostic
            .contains("type mismatch: current function requires result type [i32] but callee")
            && diagnostic.contains("returns [] (at offset 0x621)"),
        "{diagnostic}"
    );
    println!("{diagnostic}");
}

#[tokio::test]
async fn method_resume_reaches_the_second_yield() -> wasmtime::Result<()> {
    let source = fixture("interpret/kink/fixtures/execution/resume-with-storage.star");
    let component = Component::from_binary(&ENGINE, &compile_contract(&source)?)?;
    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)?;
    let mut store = Store::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    let script = contract.get_coordination_script("example")?;
    instance
        .call_coordination_script(&mut store, &script, [], &mut [])
        .await?;
    assert!(store.data().starstream.instance_stack.is_empty());
    assert!(store.data().starstream.effect_stack.is_empty());
    let [utxo] = store.data().outputs.as_slice() else {
        panic!("expected one output UTXO")
    };
    let export = contract.get_utxo("counter")?;
    let storage = utxo
        .clone()
        .storage(export.storage().unwrap())
        .call_get(&mut store)
        .await?;
    assert!(
        storage.contains(&("yield".into(), Val::S32(2))),
        "{storage:?}"
    );
    assert!(
        storage.contains(&("count".into(), Val::S64(3))),
        "{storage:?}"
    );
    assert!(
        storage.contains(&("backup".into(), Val::S64(0))),
        "{storage:?}"
    );
    println!("{storage:?}");
    Ok(())
}
