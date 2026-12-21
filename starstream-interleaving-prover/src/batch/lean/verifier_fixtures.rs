//! Concrete verifier inputs and results for refinement/VerifierFixtures.lean.
use crate::{
    CoroutineId, TraceCommitments, transaction_commitment,
    transaction_commitment::transaction_blocks,
};
use pgl_application::{F, FieldOps};
use starstream_interleaving_spec::{
    EntryCall, FIELD_MODULUS, InputToken, InputUtxo, MethodHash, Out, OutputToken, OutputUtxo,
    ResourceArguments, ResourceHandle, StarstreamValue, Step, StorageKind, events,
};

use starstream_interleaving_spec::TransactionStatement;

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

// The expected statement uses the same centered words and textual identities as replay.
fn spec_statement(s: &TransactionStatement) -> String {
    let value = |v: &StarstreamValue| {
        v.0.map(|n| {
            if n > FIELD_MODULUS / 2 && n < FIELD_MODULUS {
                i128::from(n) - i128::from(FIELD_MODULUS)
            } else {
                i128::from(n)
            }
        })
    };
    let methods = |ms: &[MethodHash]| list(ms, |m| format!("{:?}", m.to_hex()));
    format!(
        "{{ inputs := {}, input_tokens := {}, entry := ⟨{:?}, {:?}, {:?}⟩, outputs := {}, output_tokens := {}, signers := $mkSet {:?} }}",
        list(&s.inputs, |u| format!(
            "⟨{:?}, {}⟩",
            value(&u.storage),
            methods(&u.methods)
        )),
        list(&s.input_tokens, |t| format!(
            "⟨{}, {:?}⟩",
            t.owner,
            value(&t.storage)
        )),
        s.entry.script.to_hex(),
        value(&s.entry.arguments),
        s.entry.resource_ids,
        list(&s.outputs, |u| format!(
            "⟨{}, {:?}, {}⟩",
            u.utxo,
            value(&u.storage),
            methods(&u.methods)
        )),
        list(&s.output_tokens, |t| format!(
            "⟨{}, {}, {:?}⟩",
            t.token,
            t.owner,
            value(&t.storage)
        )),
        s.signers.iter().collect::<Vec<_>>(),
    )
}

pub(super) fn export() -> String {
    // Quote the data so its record types and signer set come from the importing
    // project. The standalone circuit export has no dependency on the specification.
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
            format!("some ({blocks:?}, {})", spec_statement(s))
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

    let guest_cases = export_guest_events();

    format!(
        r#"import PGLApplication

namespace StarstreamCircuit.VerifierFixtures

scoped macro "verifierVectors" mkSet:ident : term => `([
{}
])

scoped macro "guestEventVectors" : term => `([
{}
])

end StarstreamCircuit.VerifierFixtures
"#,
        cases.join(",\n"),
        guest_cases.join(",\n"),
    )
}

fn export_guest_events() -> Vec<String> {
    const M: MethodHash = MethodHash([101, 102, 103, 104, 105, 106, 107, 108]);
    const ARG: StarstreamValue = StarstreamValue([201, 202, 203, F::ORDER_U64 - 1]);
    const RES: StarstreamValue = StarstreamValue([301, 302, 303, F::ORDER_U64 / 2]);
    let resources = ResourceArguments {
        kinds: 0b00_01_10_01,
        handles: [41, 42, 43, 0],
    };
    let key: u64 = (123_u64 << 32) | 456;
    let key_lo = key as u32;
    let key_hi = (key >> 32) as u32;

    let samples: [(&str, Step, String); 29] = [
        (
            "NewUtxo",
            Step::NewUtxo {
                constructor: M,
                arguments: ARG,
            },
            format!("(.newUtxo !{:?} !{:?})", M.0, ARG.0),
        ),
        (
            "EnterConstructor",
            Step::EnterConstructor {
                constructor: M,
                arguments: ARG,
            },
            format!("(.enterConstructor !{:?} !{:?})", M.0, ARG.0),
        ),
        ("YieldBegin", Step::YieldBegin, ".yieldBegin".into()),
        (
            "RegisterMethod",
            Step::RegisterMethod { method: M },
            format!("(.registerMethod !{:?})", M.0),
        ),
        (
            "Return",
            Step::Return { result: Out(RES) },
            format!("(.returnCall !{:?})", RES.0),
        ),
        (
            "CallMethod",
            Step::CallMethod {
                resource: ResourceHandle(77),
                method: M,
                arguments: ARG,
            },
            format!("(.callMethod 77 !{:?} !{:?})", M.0, ARG.0),
        ),
        (
            "EnterCall",
            Step::EnterCall {
                resources,
                method: M,
                arguments: ARG,
            },
            format!(
                "(.enterCall !{:?} !{:?} {} !{:?})",
                M.0, ARG.0, resources.kinds, resources.handles
            ),
        ),
        (
            "SetStorageUtxo",
            Step::SetStorage {
                kind: StorageKind::Utxo,
                storage: ARG,
                entry_handle: ResourceHandle(7),
            },
            format!("(.setStorage !{:?} 0 0)", ARG.0),
        ),
        (
            "SetStorageToken",
            Step::SetStorage {
                kind: StorageKind::Token { token_type_id: 55 },
                storage: ARG,
                entry_handle: ResourceHandle(8),
            },
            format!("(.setStorage !{:?} 1 55)", ARG.0),
        ),
        (
            "GetStorage",
            Step::GetStorage { storage: Out(RES) },
            format!("(.getStorage !{:?})", RES.0),
        ),
        (
            "RaiseEffect",
            Step::RaiseEffect {
                effect: M,
                arguments: ARG,
            },
            format!("(.raiseEffect !{:?} !{:?})", M.0, ARG.0),
        ),
        (
            "EnterEffectHandler",
            Step::EnterEffectHandler {
                frame_id: 66,
                effect: M,
                arguments: ARG,
            },
            format!("(.enterEffectHandler 66 !{:?} !{:?})", M.0, ARG.0),
        ),
        (
            "ExitEffectHandler",
            Step::ExitEffectHandler { result: Out(RES) },
            format!("(.exitEffectHandler !{:?})", RES.0),
        ),
        (
            "ResumeEffect",
            Step::ResumeEffect { result: Out(RES) },
            format!("(.resumeEffect !{:?})", RES.0),
        ),
        (
            "ReceiveNewResourceHandle",
            Step::ReceiveNewResourceHandle {
                resource: Out(ResourceHandle(77)),
            },
            "(.receiveNewResourceHandle 77)".into(),
        ),
        (
            "ReceiveCallResult",
            Step::ReceiveCallResult { result: Out(RES) },
            format!("(.receiveCallResult !{:?})", RES.0),
        ),
        (
            "PushEffectHandlerFrame",
            Step::PushEffectHandlerFrame { frame_id: 66 },
            "(.pushEffectHandlerFrame 66)".into(),
        ),
        (
            "AddEffectHandler",
            Step::AddEffectHandler { effect: M },
            format!("(.addEffectHandler !{:?})", M.0),
        ),
        (
            "PopEffectHandlerFrame",
            Step::PopEffectHandlerFrame,
            ".popEffectHandlerFrame".into(),
        ),
        (
            "CallCoordinator",
            Step::CallCoordinator {
                script: M,
                arguments: ARG,
                resources,
            },
            format!(
                "(.callCoordinator !{:?} !{:?} {} !{:?})",
                M.0, ARG.0, resources.kinds, resources.handles
            ),
        ),
        (
            "AssertSignedBy",
            Step::AssertSignedBy { key },
            format!("(.assertSignedBy {key_lo} {key_hi})"),
        ),
        (
            "Attach",
            Step::Attach {
                token: ResourceHandle(77),
                destination: ResourceHandle(99),
            },
            "(.attach 77 99)".into(),
        ),
        (
            "EnterAttach",
            Step::EnterAttach {
                token_type_id: 55,
                destination: ResourceHandle(99),
            },
            "(.enterAttach 55 99)".into(),
        ),
        (
            "Upcast",
            Step::Upcast {
                source: ResourceHandle(88),
                result: Out(ResourceHandle(77)),
            },
            "(.upcast 88 77)".into(),
        ),
        (
            "GetTokenStorage",
            Step::GetTokenStorage {
                token_type_id: 55,
                storage: Out(RES),
            },
            format!("(.getTokenStorage !{:?} 55)", RES.0),
        ),
        (
            "Mint",
            Step::Mint {
                constructor: M,
                arguments: ARG,
            },
            format!("(.mint !{:?} !{:?})", M.0, ARG.0),
        ),
        (
            "EnterMint",
            Step::EnterMint {
                constructor: M,
                arguments: ARG,
                token_type_id: 55,
            },
            format!("(.enterMint !{:?} !{:?} 55)", M.0, ARG.0),
        ),
        (
            "HasMethodTrue",
            Step::HasMethod {
                resource: ResourceHandle(77),
                method: M,
                present: Out(true),
            },
            format!("(.hasMethod 77 !{:?} 1)", M.0),
        ),
        (
            "HasMethodFalse",
            Step::HasMethod {
                resource: ResourceHandle(77),
                method: M,
                present: Out(false),
            },
            format!("(.hasMethod 77 !{:?} 0)", M.0),
        ),
    ];

    // Ensure every EventKind tag 1..=27 is exercised by the fixture table.
    for tag in 1..=27_u64 {
        let kind = events::EventKind::from_tag(tag).expect("contiguous guest event tags");
        assert!(
            samples
                .iter()
                .any(|(_, step, _)| events::EventKind::for_step(step) == Some(kind)),
            "missing guest event fixture for {kind:?}"
        );
    }

    samples
        .into_iter()
        .map(|(name, step, expr)| {
            let blocks = events::encode(&step);
            assert!(!blocks.is_empty(), "{name}");
            format!("  ({name:?}, {expr}, {blocks:?})")
        })
        .collect()
}

#[test]
fn verifier_accepts_expected_fixtures() {
    export();
}
