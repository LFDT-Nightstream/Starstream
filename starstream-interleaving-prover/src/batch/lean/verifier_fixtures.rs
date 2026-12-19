//! Concrete verifier inputs and results for quint-lean/VerifierFixtures.lean.
use crate::{
    CoroutineId, TraceCommitments, transaction_commitment,
    transaction_commitment::transaction_blocks,
};
use pgl_application::{F, FieldOps};
use starstream_interleaving_spec::{
    EntryCall, InputToken, InputUtxo, MethodHash, OutputToken, OutputUtxo, StarstreamValue,
    TransactionStatement, quint::transaction_literal,
};

fn list<T>(items: &[T], render: impl Fn(&T) -> String) -> String {
    format!(
        "[{}]",
        items.iter().map(render).collect::<Vec<_>>().join(", ")
    )
}

fn statement(s: &TransactionStatement) -> String {
    let methods = |ms: &[MethodHash]| list(ms, |m| format!("!{:?}", m.0));
    format!(
        "{{ inputs := {}, inputTokens := {}, entry := ⟨!{:?}, !{:?}, !{:?}⟩, outputs := {}, outputTokens := {}, signers := {:?} }}",
        list(&s.inputs, |u| format!(
            "⟨!{:?}, {}⟩",
            u.storage.0,
            methods(&u.methods)
        )),
        list(&s.input_tokens, |t| format!(
            "⟨{}, !{:?}⟩",
            t.owner, t.storage.0
        )),
        s.entry.script.0,
        s.entry.arguments.0,
        s.entry.resource_ids,
        list(&s.outputs, |u| format!(
            "⟨{}, !{:?}, {}⟩",
            u.utxo,
            u.storage.0,
            methods(&u.methods)
        )),
        list(&s.output_tokens, |t| format!(
            "⟨{}, {}, !{:?}⟩",
            t.token, t.owner, t.storage.0
        )),
        s.signers.iter().collect::<Vec<_>>(),
    )
}

pub(super) fn export() -> String {
    // Quote the data so its record types and signer set come from the importing
    // project. The standalone circuit export has no dependency on Quint.
    let mut cases = Vec::new();
    let mut check = |name: &str, s: &TransactionStatement, counts: [u32; 3], valid: bool| {
        // VerifierRoots represents only contiguous ranges. Give every limb a distinct value.
        let mut roots = TraceCommitments::new();
        let mut group = |kind: fn(u32) -> CoroutineId, start, count| -> String {
            let mut values = vec![];
            for i in start..start + count {
                let id = kind(i).encoded();
                let root = std::array::from_fn(|j| 1000 + 4 * u64::from(id) + j as u64);
                roots.insert(id, root);
                values.push(root);
            }
            list(&values, |r| format!("!{r:?}"))
        };
        let utxos = group(CoroutineId::Utxo, 0, counts[0]);
        let tokens = group(CoroutineId::Token, 0, counts[1]);
        let coords = group(CoroutineId::Coord, 1, counts[2]);
        let accepted = transaction_commitment(s, &roots).is_ok();
        assert_eq!(accepted, valid, "{name}");
        let expected = if accepted {
            let mut blocks = Vec::new();
            transaction_blocks(s, &roots, |b| blocks.push(b.map(|x| x.as_canonical_u64())))
                .expect("the verifier accepted this statement");
            // The literal contains only records, lists, a signer set, integers and hex strings.
            let quint = transaction_literal(s)
                .replace(": ", " := ")
                .replace("List(", "[")
                .replace("Set(", "$mkSet [")
                .replace(')', "]");
            format!("some ({blocks:?}, {quint})")
        } else {
            "none".to_owned()
        };
        cases.push(format!(
            "  ⟨{name:?}, {}, ⟨{utxos}, {tokens}, {coords}⟩, {expected}⟩",
            statement(s)
        ));
    };

    let a = MethodHash([1, 2, 3, 4, 5, 6, 7, 8]);
    let b = MethodHash([9, 10, 11, 12, 13, 14, 15, u32::MAX]);
    let mut s = TransactionStatement {
        inputs: vec![],
        input_tokens: vec![],
        outputs: vec![],
        output_tokens: vec![],
        signers: Default::default(),
        entry: EntryCall {
            script: a,
            arguments: StarstreamValue([
                0,
                F::ORDER_U64 / 2,
                F::ORDER_U64 / 2 + 1,
                F::ORDER_U64 - 1,
            ]),
            resource_ids: [0; 4],
        },
    };
    check("Empty", &s, [0, 0, 1], true);
    check("MissingEntryRoot", &s, [0, 0, 0], false);

    let value = |n| StarstreamValue([n, n + 1, n + 2, n + 3]);
    s.signers.extend([7, 1 << 40]);
    s.inputs = vec![
        InputUtxo {
            storage: value(10),
            methods: vec![a, b],
        },
        InputUtxo {
            storage: value(20),
            methods: vec![b],
        },
    ];
    check("AllConsumed", &s, [2, 0, 1], true);
    check("TooFewUtxos", &s, [1, 0, 1], false);
    s.input_tokens.push(InputToken {
        owner: 1,
        storage: value(30),
    });
    check("MissingTokenOutput", &s, [2, 0, 1], false);
    s.entry.resource_ids = [
        CoroutineId::Utxo(1).encoded(),
        0,
        CoroutineId::Token(0).encoded(),
        CoroutineId::Utxo(0).encoded(),
    ];
    // UTXO 1 is consumed, UTXO 2 and token 1 are new.
    s.outputs = vec![
        OutputUtxo {
            utxo: 0,
            storage: value(40),
            methods: vec![b, a, b],
        },
        OutputUtxo {
            utxo: 2,
            storage: value(50),
            methods: vec![],
        },
    ];
    s.output_tokens = vec![
        OutputToken {
            token: 0,
            owner: 2,
            storage: value(60),
        },
        OutputToken {
            token: 1,
            owner: 0,
            storage: value(70),
        },
    ];
    let counts = [3, 2, 2];
    check("Mixed", &s, counts, true);
    check("MissingTokenRoot", &s, [3, 1, 2], false);
    check("ExtraTokenRoot", &s, [3, 3, 2], false);
    check("MissingUtxoRoot", &s, [2, 2, 2], false);
    let mut reject = |name, change: fn(&mut TransactionStatement)| {
        let mut changed = s.clone();
        change(&mut changed);
        check(name, &changed, counts, false);
    };
    reject("UnloadedUtxo", |s| {
        s.entry.resource_ids[0] = CoroutineId::Utxo(2).encoded()
    });
    reject("UnloadedToken", |s| {
        s.entry.resource_ids[0] = CoroutineId::Token(1).encoded()
    });
    reject("Coordinator", |s| {
        s.entry.resource_ids[0] = CoroutineId::Coord(1).encoded()
    });
    reject("InvalidKind", |s| s.entry.resource_ids[0] = 3);
    reject("BadInputOwner", |s| s.input_tokens[0].owner = 2);
    reject("ConsumedOwner", |s| s.output_tokens[0].owner = 1);
    reject("BadTokenIndex", |s| s.output_tokens[1].token = 0);
    reject("ReversedOutputs", |s| s.outputs.reverse());
    reject("DuplicateOutput", |s| s.outputs.push(s.outputs[1].clone()));

    // Both tokens now come from the last input UTXO. No tokens are minted.
    s.input_tokens.push(InputToken {
        owner: 1,
        storage: value(80),
    });
    s.entry.resource_ids[1] = CoroutineId::Token(1).encoded();
    check("EqualTokenCounts", &s, counts, true);

    format!(
        r#"import PGLApplication

namespace StarstreamCircuit.VerifierFixtures

scoped macro "verifierVectors" mkSet:ident : term => `([
{}
])

end StarstreamCircuit.VerifierFixtures
"#,
        cases.join(",\n")
    )
}

#[test]
fn verifier_accepts_expected_fixtures() {
    export();
}
