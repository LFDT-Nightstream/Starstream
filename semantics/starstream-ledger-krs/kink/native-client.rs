use std::cell::RefCell;
use std::collections::HashMap;

use bytes::Bytes;
use sha2::{Digest, Sha256};
use starstream_ledger::client::CoordinationScriptArg;
use starstream_ledger::client::runtime::{Client, Ctx, call_coordination_script, compile_contract};
use starstream_ledger::{TransactionInput, TransactionOutput, encode_digest};
use wasmtime::component::Val;
use wasmtime::{Engine, Store};
use wasmtime_wizer::Wizer;

mod common;

#[derive(Default)]
struct LedgerFixture {
    available: HashMap<[u8; 32], Bytes>,
    requests: RefCell<Vec<[u8; 32]>>,
    genesis: Vec<TransactionOutput>,
}

impl Client for LedgerFixture {
    async fn get_contract(&self, digest: [u8; 32]) -> anyhow::Result<Bytes> {
        self.requests.borrow_mut().push(digest);
        self.available
            .get(&digest)
            .cloned()
            .ok_or_else(|| anyhow::anyhow!("fixture contract is missing"))
    }

    async fn get_input_utxo(&self, input: &TransactionInput) -> anyhow::Result<TransactionOutput> {
        anyhow::ensure!(
            input.transaction.is_none(),
            "fixture only serves genesis references"
        );
        self.genesis
            .get(input.index as usize)
            .cloned()
            .ok_or_else(|| anyhow::anyhow!("fixture output is missing"))
    }
}

#[tokio::test]
async fn declared_token_dependency() -> anyhow::Result<()> {
    // Compile the dependency from the original Starstream source. The minimal
    // importing component isolates token dependency loading.
    let callee: Bytes = common::compile_contract(include_str!(
        "../../starstream-to-wasm/tests/inputs/token_attach.star"
    ))?
    .into();
    let digest: [u8; 32] = Sha256::digest(&callee).into();
    let external_id = encode_digest(&digest);
    let component = |annotation: &str| {
        wat::parse_str(format!(
            r#"(component
            (type $token-interface (instance (export "token" (type (sub resource)))))
            (import "starstream:token/my-token" {annotation} (instance (type $token-interface)))
        )"#
        ))
    };
    let root = component(&format!(r#"(external-id "{external_id}")"#))?;
    let mut config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let wizer = Wizer::new();

    let client = LedgerFixture {
        available: HashMap::from([(digest, callee)]),
        ..LedgerFixture::default()
    };
    let mut imports = HashMap::new();
    compile_contract(&client, &engine, &wizer, &root, None, &mut imports).await?;
    assert!(imports[&digest].contract.is_some());
    compile_contract(&client, &engine, &wizer, &root, None, &mut imports).await?;
    assert_eq!(&*client.requests.borrow(), &[digest]);

    let invalid = component("")?;
    let error = compile_contract(&client, &engine, &wizer, &invalid, None, &mut imports)
        .await
        .err()
        .expect("token import without an identity");
    assert!(
        error
            .to_string()
            .contains("external-id` missing for token import"),
        "{error:#}"
    );
    assert_eq!(&*client.requests.borrow(), &[digest]);

    let missing = LedgerFixture::default();
    let error = compile_contract(&missing, &engine, &wizer, &root, None, &mut HashMap::new())
        .await
        .err()
        .expect("unavailable imported component");
    assert!(
        error.to_string().contains("fixture contract is missing"),
        "{error:#}"
    );
    assert_eq!(&*missing.requests.borrow(), &[digest]);
    Ok(())
}

#[tokio::test]
async fn hydrated_input_and_fresh_output_order() -> anyhow::Result<()> {
    let source = r#"
        abi CounterApi { fn retire(); }

        utxo Counter {
            storage { let mut count: i64; }
            main fn new(pub initial: i64) {
                count = initial;
                yield(CounterApi);
            }
            impl CounterApi { fn retire() { resume; } }
        }

        script fn setup(initial: i64) { let counter = Counter::new(initial); }
        script fn spend(first: Counter, second: Counter) {
            first.retire();
            let fresh = Counter::new(99);
        }
    "#;
    let wasm = common::compile_contract(source)?;
    let mut config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let wizer = Wizer::new();
    let mut client = LedgerFixture::default();
    let mut imports = HashMap::new();
    let contract = compile_contract(&client, &engine, &wizer, &wasm, None, &mut imports).await?;
    let setup = contract.get_coordination_script("setup")?;

    for initial in [20, 40, 99] {
        let (created, _) = call_coordination_script(
            &mut Store::new(&engine, Ctx::default()),
            &client,
            &wizer,
            &contract,
            &wasm,
            &setup,
            &mut imports,
            vec![CoordinationScriptArg::Val(Val::S64(initial))],
            &mut [],
            &mut vec![],
            None,
        )
        .await?;
        let [output] = created.outputs.try_into().expect("one setup output");
        client.genesis.push(output);
    }

    let inputs = [TransactionInput::genesis(1), TransactionInput::genesis(0)];
    let (transaction, _) = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &client,
        &wizer,
        &contract,
        &wasm,
        &contract.get_coordination_script("spend")?,
        &mut imports,
        inputs
            .iter()
            .cloned()
            .map(CoordinationScriptArg::Utxo)
            .collect(),
        &mut [],
        &mut vec![],
        None,
    )
    .await?;
    assert_eq!(transaction.inputs, inputs);
    let [survivor, fresh] = transaction.outputs.as_slice() else {
        anyhow::bail!("expected a surviving input followed by a new output")
    };
    assert_eq!(survivor.input, Some(1));
    assert_eq!(survivor.contract, client.genesis[0].contract);
    assert_eq!(survivor.instance, client.genesis[0].instance);
    assert_eq!(survivor.storage, client.genesis[0].storage);
    assert_eq!(fresh.input, None);
    assert_eq!(fresh.contract, client.genesis[2].contract);
    assert_eq!(fresh.instance, client.genesis[2].instance);
    assert_eq!(fresh.storage, client.genesis[2].storage);
    Ok(())
}
