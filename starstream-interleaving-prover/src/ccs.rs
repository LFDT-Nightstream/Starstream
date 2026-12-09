use std::iter;

use neo_application::{ApplicationRelation, TaggedR1csBuilder, ZeroTest};
use neo_math::F;
use p3_field::PrimeCharacteristicRing;

pub(crate) use crate::ccs::layout::{COL_ONE, PUBLIC_INPUTS};
use crate::{
    ccs::{
        layout::{
            COL_ABI_GENERATION_AFTER, COL_ABI_GENERATION_BEFORE, COL_ABI_UTXO_INDEX,
            COL_CALL_FRAME_CONSTRUCTOR, COL_CALL_FRAME_IS_EFFECT, COL_CALL_FRAME_SAVED_PHASE,
            COL_CALL_SP_AFTER, COL_CALL_SP_BEFORE, COL_CALL_SP_BEFORE_INVERSE,
            COL_CALL_STACK_MUL_STRIDE_8, COL_CALL_STACK_POP, COL_CALL_STACK_PUSH,
            COL_CALL_STACK_TOP, COL_CALL_TARGET, COL_CURR_AFTER, COL_CURR_BEFORE,
            COL_CURR_PHASE_AFTER, COL_CURR_PHASE_BEFORE, COL_EVENT_OWNER_STRIDE_8,
            COL_METHOD_INDEX, COL_METHOD_LOOKUP, COL_METHOD_TABLE_ADDR, COL_NEXT_TOKEN_ID_BEFORE,
            COL_NEXT_UTXO_ID_AFTER, COL_NEXT_UTXO_ID_BEFORE, COL_RESOURCE_RESOLVER_ADDR_CID,
            COL_RESOURCE_RESOLVER_READ, COL_RESOURCE_RESOLVER_VALUE, COL_RESOURCE_RESOLVER_WRITE,
            COL_RESULT_ROOT, COL_SEL_CALL_METHOD, COL_SEL_NEW_UTXO,
            COL_SEL_RECEIVE_NEW_RESOURCE_HANDLE, COL_UNIT_RETURN_WEIGHT, SELECTORS,
            range_check_layout,
        },
        tags::{ConstraintScope, always, opcode_tag, opcode_tags},
    },
    ivc_state::CoroutineKind,
    opcode::{Opcode, selector_sum},
};

pub(crate) const CALL_TARGET_ZERO_TEST: ZeroTest = ZeroTest::column(
    COL_CALL_TARGET,
    layout::COL_CALL_TARGET_INVERSE,
    layout::COL_CALL_TARGET_IS_ZERO,
);

pub(crate) mod layout;
pub(crate) mod tags;

type R1csBuilder = neo_application::R1csBuilder<ConstraintScope>;

pub fn build_relation() -> Result<ApplicationRelation<ConstraintScope>, crate::Error> {
    let range_checks = range_check_layout();
    let column_registry = range_checks.columns().clone();

    let mut builder = R1csBuilder::new(PUBLIC_INPUTS, COL_ONE)?;
    let mut b = builder.tagged(always("unlabeled"));

    b.with_tag(always("unbound memory value is zero"), |b| {
        b.push_linear_zero([(layout::COL_UNBOUND_VALUE, F::ONE)]);
    });

    b.with_tag(always("opcode selectors are one-hot"), |b| {
        b.push_row(
            SELECTORS.iter().map(|col| (*col, F::ONE)),
            [(COL_ONE, F::ONE)],
            [(COL_ONE, F::ONE)],
        );
    });

    b.with_tag(always("execution requires nonempty call stack"), |b| {
        b.push_row(
            [(COL_CALL_SP_BEFORE, F::ONE)],
            [(COL_CALL_SP_BEFORE_INVERSE, F::ONE)],
            Opcode::all()
                .into_iter()
                .filter(Opcode::is_execution)
                .map(|opcode| (opcode.selector(), F::ONE)),
        );
    });

    b.with_tag(
        opcode_tag("padding preserves state", Opcode::Padding),
        |b| {
            // The commitment write port is disabled on padding. The event
            // gadget stutters its chain locally, without reading/writing RAM.
            for group in crate::ivc_state::build_ivc_state_continuity_links() {
                for link in group.links {
                    require_equal(
                        b,
                        Opcode::Padding,
                        link.previous_step_column,
                        link.next_step_column,
                    );
                }
            }
        },
    );

    b.with_tag(always("non-execution preserves coroutine state"), |b| {
        // Padding already preserves these carried columns above. The entry
        // call is the one host step that hands control to a coroutine.
        let non_execution = Opcode::all()
            .into_iter()
            .filter(|op| {
                !op.is_execution() && !matches!(op, Opcode::Padding | Opcode::BeginExecution)
            })
            .map(|op| (op.selector(), F::ONE))
            .collect::<Vec<_>>();
        b.push_row(
            non_execution.iter().copied(),
            [
                (COL_CURR_PHASE_AFTER, F::ONE),
                (COL_CURR_PHASE_BEFORE, -F::ONE),
            ],
            [],
        );
    });

    crate::transaction::constraints(&mut b);

    let curr_switching_opcodes = Opcode::all()
        .iter()
        .copied()
        .filter(Opcode::switches_curr)
        .collect::<Vec<_>>();

    b.with_tag(always("current coroutine transition"), |b| {
        b.push_row(
            curr_switching_opcodes
                .iter()
                .map(|opcode| (opcode.selector(), F::ONE)),
            [(COL_CALL_TARGET, F::ONE), (COL_CURR_BEFORE, -F::ONE)],
            [(COL_CURR_AFTER, F::ONE), (COL_CURR_BEFORE, -F::ONE)],
        );
    });

    b.with_tag(always("call target zero test"), |b| {
        CALL_TARGET_ZERO_TEST.push_constraints(b);
    });

    // One-hot selectors make the RHS the active opcode's required flag value.
    let effect_frame_opcodes = Opcode::all()
        .iter()
        .copied()
        .filter(|op| op.required_effect_frame().is_some())
        .collect::<Vec<_>>();
    b.with_tag(
        opcode_tags("effect frame requirements", &effect_frame_opcodes),
        |b| {
            b.push_row(
                effect_frame_opcodes
                    .iter()
                    .map(|op| (op.selector(), F::ONE)),
                [(COL_CALL_FRAME_IS_EFFECT, F::ONE)],
                effect_frame_opcodes
                    .iter()
                    .filter(|op| op.required_effect_frame() == Some(true))
                    .map(|op| (op.selector(), F::ONE)),
            );
        },
    );

    let constructor_frame_opcodes = Opcode::all()
        .iter()
        .copied()
        .filter(|op| op.required_constructor_frame().is_some())
        .collect::<Vec<_>>();
    b.with_tag(
        opcode_tags("constructor frame requirements", &constructor_frame_opcodes),
        |b| {
            b.push_row(
                constructor_frame_opcodes
                    .iter()
                    .map(|op| (op.selector(), F::ONE)),
                [(COL_CALL_FRAME_CONSTRUCTOR, F::ONE)],
                constructor_frame_opcodes
                    .iter()
                    .filter(|op| op.required_constructor_frame() == Some(true))
                    .map(|op| (op.selector(), F::ONE)),
            );
        },
    );

    b.with_tag(always("storage load kind and next token index"), |b| {
        b.push_linear_zero([
            (layout::COL_SEL_SET_STORAGE, F::ONE),
            (layout::COL_TOKEN_LOAD, -F::ONE),
            (layout::COL_UTXO_LOAD, -F::ONE),
        ]);
        b.push_linear_zero([
            (layout::COL_TOKEN_INTERFACE_WRITE, F::ONE),
            (layout::COL_TOKEN_LOAD, -F::ONE),
            (layout::COL_SEL_ENTER_MINT, -F::ONE),
        ]);
        b.push_linear_zero([
            (layout::COL_NEXT_TOKEN_ID_AFTER, F::ONE),
            (COL_NEXT_TOKEN_ID_BEFORE, -F::ONE),
            (layout::COL_SEL_MINT, -F::ONE),
            (layout::COL_TOKEN_LOAD, -F::ONE),
        ]);
    });
    b.with_tag(always("next UTXO allocator transition"), |b| {
        b.push_linear_zero([
            (COL_NEXT_UTXO_ID_AFTER, F::ONE),
            (COL_NEXT_UTXO_ID_BEFORE, -F::ONE),
            (COL_SEL_NEW_UTXO, -F::ONE),
            (layout::COL_UTXO_LOAD, -F::ONE),
        ]);
    });

    let coordinator_allocating_opcodes = Opcode::all()
        .into_iter()
        .filter(Opcode::allocates_coordinator)
        .collect::<Vec<_>>();
    b.with_tag(always("next coordinator allocator transition"), |b| {
        b.push_linear_zero(
            [
                (layout::COL_NEXT_COORD_ID_AFTER, F::ONE),
                (layout::COL_NEXT_COORD_ID_BEFORE, -F::ONE),
            ]
            .into_iter()
            .chain(
                coordinator_allocating_opcodes
                    .iter()
                    .map(|op| (op.selector(), -F::ONE)),
            ),
        );
    });
    b.with_tag(
        opcode_tags(
            "script calls target a fresh coordinator",
            &coordinator_allocating_opcodes,
        ),
        |b| {
            // Coord(i) is packed as 4 * i. An instance never runs twice, so
            // a callee's state cannot leak between calls.
            b.push_row(
                selector_sum(coordinator_allocating_opcodes.iter().copied()),
                [
                    (COL_CALL_TARGET, F::ONE),
                    (layout::COL_NEXT_COORD_ID_BEFORE, -F::new(4)),
                ],
                [],
            );
        },
    );

    b.with_tag(
        opcode_tags(
            "casts preserve the resolved coroutine",
            &[Opcode::Upcast, Opcode::Downcast],
        ),
        |b| {
            for op in [Opcode::Upcast, Opcode::Downcast] {
                require_equal(
                    b,
                    op,
                    layout::COL_RESOURCE_RESOLVER_ADDR_HANDLE,
                    layout::COL_RESOURCE_RESOLVER_SECOND_ADDR_HANDLE,
                );
                require_equal(b, op, COL_RESOURCE_RESOLVER_ADDR_CID, COL_CURR_BEFORE);
                require_equal(
                    b,
                    op,
                    COL_RESOURCE_RESOLVER_VALUE,
                    layout::COL_RESOLVER_SECOND_VALUE,
                );
                let [lo, hi] = coroutine_kind_bits(layout::COL_RESOLVER_SECOND_VALUE);
                b.push_gated_linear_zero(
                    op.selector(),
                    [(lo, F::ONE), (hi, F::ONE), (COL_ONE, -F::ONE)],
                );
            }
        },
    );
    b.with_tag(
        opcode_tag("a type test resolves a UTXO or token", Opcode::HasType),
        |b| {
            let op = Opcode::HasType;
            require_equal(b, op, COL_RESOURCE_RESOLVER_ADDR_CID, COL_CURR_BEFORE);
            let [lo, hi] = coroutine_kind_bits(COL_RESOURCE_RESOLVER_VALUE);
            b.push_gated_linear_zero(
                op.selector(),
                [(lo, F::ONE), (hi, F::ONE), (COL_ONE, -F::ONE)],
            );
        },
    );
    b.with_tag(
        opcode_tag(
            "types are declared in the constructor or mint",
            Opcode::DeclareType,
        ),
        |b| {
            require_phase_before(
                b,
                Opcode::DeclareType,
                crate::ivc_state::CurrPhase::ConstructorExecuting,
            );
        },
    );
    b.with_tag(always("resource types"), |b| {
        b.push_linear_zero([
            (layout::COL_RESOURCE_TYPE_WRITE, F::ONE),
            (layout::COL_SEL_SET_STORAGE, -F::ONE),
            (layout::COL_SEL_DECLARE_TYPE, -F::ONE),
        ]);
        b.push_linear_zero([
            (layout::COL_RESOURCE_TYPE_READ, F::ONE),
            (layout::COL_SEL_HAS_TYPE, -F::ONE),
            (layout::COL_SEL_DOWNCAST, -F::ONE),
        ]);
        // Unwritten RAM cells are zero, so a declared type is stored as its index + 1.
        let difference = [
            (layout::COL_RESOURCE_TYPE, F::ONE),
            (COL_METHOD_INDEX, -F::ONE),
            (COL_ONE, -F::ONE),
        ];
        b.push_gated_linear_zero(layout::COL_RESOURCE_TYPE_WRITE, difference);
        b.push_gated_linear_zero(layout::COL_SEL_DOWNCAST, difference);
        b.push_row(
            [(layout::COL_TYPE_PRESENT, F::ONE)],
            [(COL_ONE, F::ONE), (layout::COL_SEL_HAS_TYPE, -F::ONE)],
            [],
        );
        b.push_row(difference, [(layout::COL_TYPE_PRESENT, F::ONE)], []);
        b.push_row(
            difference,
            [(layout::COL_TYPE_DIFF_INVERSE, F::ONE)],
            [
                (layout::COL_SEL_HAS_TYPE, F::ONE),
                (layout::COL_TYPE_PRESENT, -F::ONE),
            ],
        );
    });
    b.with_tag(always("resource resolver access flags"), |b| {
        b.push_linear_zero([
            (layout::COL_RESOLVER_SECOND_READ, F::ONE),
            (layout::COL_SEL_UPCAST, -F::ONE),
            (layout::COL_SEL_DOWNCAST, -F::ONE),
            (layout::COL_SEL_ATTACH, -F::ONE),
        ]);
        b.push_linear_zero([
            (COL_RESOURCE_RESOLVER_READ, F::ONE),
            (COL_SEL_CALL_METHOD, -F::ONE),
            (layout::COL_SEL_HAS_METHOD, -F::ONE),
            (layout::COL_SEL_HAS_TYPE, -F::ONE),
            (layout::COL_SEL_ATTACH, -F::ONE),
        ]);
        b.push_linear_zero([
            (COL_RESOURCE_RESOLVER_WRITE, F::ONE),
            (COL_SEL_RECEIVE_NEW_RESOURCE_HANDLE, -F::ONE),
            (layout::COL_SEL_ENTER_ATTACH, -F::ONE),
        ]);
    });

    b.with_tag(always("method lookup selectors"), |b| {
        b.push_linear_zero([
            (COL_METHOD_LOOKUP, F::ONE),
            (Opcode::RegisterMethod.selector(), -F::ONE),
            (Opcode::PreloadMethod.selector(), -F::ONE),
            (Opcode::CallMethod.selector(), -F::ONE),
            (layout::COL_SEL_HAS_METHOD, -F::ONE),
            (Opcode::ReadAbi.selector(), -F::ONE),
            (Opcode::RaiseEffect.selector(), -F::ONE),
            (Opcode::EnterEffectHandler.selector(), -F::ONE),
            (Opcode::SkipEffectHandler.selector(), -F::ONE),
            (Opcode::AddEffectHandler.selector(), -F::ONE),
            (Opcode::SetStorage.selector(), -F::ONE),
            (layout::COL_SEL_DECLARE_TYPE, -F::ONE),
            (layout::COL_SEL_HAS_TYPE, -F::ONE),
            (layout::COL_SEL_DOWNCAST, -F::ONE),
        ]);
        b.push_linear_zero([
            (layout::COL_ABI_GENERATION_READ, F::ONE),
            (Opcode::RegisterMethod.selector(), -F::ONE),
            (Opcode::PreloadMethod.selector(), -F::ONE),
            (Opcode::CallMethod.selector(), -F::ONE),
            (layout::COL_SEL_HAS_METHOD, -F::ONE),
        ]);
    });

    b.with_tag(always("method dictionary length"), |b| {
        b.push_linear_zero([
            (layout::COL_METHOD_DICTIONARY_LEN_BEFORE, F::ONE),
            (layout::COL_METHOD_DICTIONARY_LEN_AFTER, -F::ONE),
        ]);
        b.push_gated_linear_zero(
            COL_METHOD_LOOKUP,
            [
                (layout::COL_METHOD_DICTIONARY_LEN_BEFORE, F::ONE),
                (COL_METHOD_INDEX, -F::ONE),
                (COL_ONE, -F::ONE),
                (layout::COL_METHODS_AFTER_INDEX, -F::ONE),
            ],
        );
    });
    b.with_tag(always("method table lookup addresses"), |b| {
        for (offset, address) in COL_METHOD_TABLE_ADDR.iter().enumerate() {
            b.push_row(
                [(COL_METHOD_LOOKUP, F::ONE)],
                [
                    (COL_METHOD_INDEX, F::new(8)),
                    (COL_ONE, F::new(offset as u64)),
                ],
                [(*address, F::ONE)],
            );
        }
    });

    b.with_tag(always("signer key lookup addresses"), |b| {
        for (offset, address) in layout::COL_SIGNER_KEY_ADDR.into_iter().enumerate() {
            b.push_row(
                [(Opcode::AssertSignedBy.selector(), F::ONE)],
                [
                    (
                        layout::COL_SIGNER_INDEX,
                        F::new(layout::SIGNER_KEY_LIMBS as u64),
                    ),
                    (COL_ONE, F::new(offset as u64)),
                ],
                [(address, F::ONE)],
            );
        }
    });

    // TODO(perf): Consider gating these call-stack address derivations and
    // assigning zero on rows without a call-stack memory access. Nightstream's
    // Ajtai commitment path has sparse/zero fast paths, so at large batch sizes
    // the commitment savings may outweigh the cost of gated constraints.
    // Benchmark both layouts once proof batching is wired.
    //
    // A push writes at the next free address (`sp`), while peeks and pops read
    // the current top (`sp - 1`). The corresponding access flag, or Return's
    // selector for its data-dependent pop, selects the latter address.
    // Each frame field has its own memory. A one-word field of frame `n` is
    // at address `n`. The effect argument has eight words, at `8n..8n + 8`.
    b.with_tag(always("call stack expected-address stride (8)"), |b| {
        COL_CALL_STACK_MUL_STRIDE_8
            .iter()
            .enumerate()
            .for_each(|(i, col)| {
                b.push_linear_zero([
                    (layout::COL_CALL_STACK_FRAME, F::new(8)),
                    (COL_ONE, F::new(i as u64)),
                    (*col, -F::ONE),
                ]);
            });
        b.push_linear_zero([
            (layout::COL_CALL_STACK_FRAME, F::ONE),
            (COL_CALL_SP_BEFORE, -F::ONE),
            (COL_CALL_STACK_TOP, F::ONE),
            (COL_CALL_STACK_POP, F::ONE),
            (layout::COL_SEL_RETURN, F::ONE),
        ]);
    });

    // A root's address is its owner's local index times eight. The packed id
    // is `4 * index + kind`, so `8 * index` is twice the untagged owner.
    b.with_tag(always("event owner mul stride (8)"), |b| {
        let [lo, hi] = coroutine_kind_bits(layout::COL_EVENT_OWNER);
        COL_EVENT_OWNER_STRIDE_8
            .iter()
            .enumerate()
            .for_each(|(i, col)| {
                b.push_linear_zero([
                    (layout::COL_EVENT_OWNER, F::new(2)),
                    (lo, -F::new(2)),
                    (hi, -F::new(4)),
                    (COL_ONE, F::new(i as u64)),
                    (*col, -F::ONE),
                ]);
            });
    });
    // The three coroutine kinds share address columns but use separate root memories.
    b.with_tag(always("trace commitment memory selection"), |b| {
        let [lo, hi] = coroutine_kind_bits(layout::COL_EVENT_OWNER);
        b.push_gated_linear_zero(
            layout::COL_UTXO_LOAD,
            [(layout::COL_TOKEN_INTERFACE, F::ONE)],
        );
        b.push_row(
            [(layout::COL_TOKEN_EVENT, F::ONE)],
            [
                (COL_ONE, F::ONE),
                (layout::COL_TOKEN_LOAD, -F::ONE),
                (layout::COL_SEL_ENTER_ATTACH, -F::ONE),
                (layout::COL_SEL_ENTER_MINT, -F::ONE),
                (layout::COL_SEL_GET_TOKEN_STORAGE, -F::ONE),
                (layout::COL_SEL_HAS_METHOD, -F::ONE),
                (layout::COL_SEL_UPCAST, -F::ONE),
                (layout::COL_SEL_DECLARE_TYPE, -F::ONE),
                (layout::COL_SEL_HAS_TYPE, -F::ONE),
                (layout::COL_SEL_DOWNCAST, -F::ONE),
                (layout::COL_SEL_ASSERT_SIGNED_BY, -F::ONE),
                (layout::COL_SEL_RETURN, -F::ONE),
            ],
            [],
        );
        b.push_gated_linear_zero(layout::COL_TOKEN_LOAD, [(hi, F::ONE), (COL_ONE, -F::ONE)]);
        b.push_row(
            [(layout::COL_EVENT_ACTIVE, F::ONE)],
            [(hi, F::ONE)],
            [(layout::COL_TOKEN_EVENT, F::ONE)],
        );
        b.push_row(
            [(layout::COL_EVENT_ACTIVE, F::ONE)],
            [(lo, F::ONE)],
            [(layout::COL_UTXO_EVENT, F::ONE)],
        );
        b.push_row(
            [(layout::COL_EVENT_ACTIVE, F::ONE)],
            [(COL_ONE, F::ONE), (lo, -F::ONE), (hi, -F::ONE)],
            [(layout::COL_COORD_EVENT, F::ONE)],
        );
        // The final-root reads name their memory by opcode.
        require_coroutine_kind(
            b,
            Opcode::SkipConsumed,
            layout::COL_EVENT_OWNER,
            CoroutineKind::Utxo,
        );
        require_coroutine_kind(
            b,
            Opcode::FinalizeCoordinator,
            layout::COL_EVENT_OWNER,
            CoroutineKind::Coord,
        );
    });

    let call_stack_pushing_opcodes = Opcode::all()
        .iter()
        .copied()
        .filter(|op| op.pushes_to_call_stack())
        .collect::<Vec<_>>();

    b.with_tag(
        opcode_tags("sp' = sp+1 on push", &call_stack_pushing_opcodes),
        |b| {
            b.push_row(
                call_stack_pushing_opcodes
                    .iter()
                    .map(|op| (op.selector(), F::ONE)),
                [
                    (COL_CALL_SP_AFTER, F::ONE),
                    (COL_CALL_SP_BEFORE, -F::ONE),
                    (COL_ONE, -F::ONE),
                ],
                [],
            );

            b.push_linear_zero(
                call_stack_pushing_opcodes
                    .iter()
                    .map(|op| (op.selector(), F::ONE))
                    .chain(iter::once((COL_CALL_STACK_PUSH, -F::ONE))),
            );
        },
    );

    let call_stack_poping_opcodes = Opcode::all()
        .iter()
        .copied()
        .filter(|op| op.pops_from_call_stack_unconditionally())
        .collect::<Vec<_>>();

    b.with_tag(
        opcode_tags("sp' = sp-1 on pop", &call_stack_poping_opcodes),
        |b| {
            b.push_row(
                call_stack_poping_opcodes
                    .iter()
                    .map(|op| (op.selector(), F::ONE)),
                [
                    (COL_CALL_SP_AFTER, F::ONE),
                    (COL_CALL_SP_BEFORE, -F::ONE),
                    (COL_ONE, F::ONE),
                ],
                [],
            );

            b.push_linear_zero(
                call_stack_poping_opcodes
                    .iter()
                    .map(|op| (op.selector(), F::ONE))
                    .chain(iter::once((COL_CALL_STACK_POP, -F::ONE))),
            );
        },
    );

    let call_stack_preserving_opcodes = Opcode::all()
        .iter()
        .copied()
        .filter(|op| {
            !op.pushes_to_call_stack()
                && !op.pops_from_call_stack_unconditionally()
                && *op != Opcode::Return
        })
        .collect::<Vec<_>>();

    b.with_tag(
        opcode_tags(
            "sp' = sp when the call stack is preserved",
            &call_stack_preserving_opcodes,
        ),
        |b| {
            b.push_row(
                call_stack_preserving_opcodes
                    .iter()
                    .map(|op| (op.selector(), F::ONE)),
                [(COL_CALL_SP_AFTER, F::ONE), (COL_CALL_SP_BEFORE, -F::ONE)],
                [],
            );
        },
    );

    let call_stack_peeking_opcodes = Opcode::all()
        .iter()
        .copied()
        .filter(|op| op.peeks_call_stack_top())
        .collect::<Vec<_>>();

    b.with_tag(
        opcode_tags(
            "reads the top of the stack without popping",
            &call_stack_peeking_opcodes,
        ),
        |b| {
            b.push_linear_zero(
                call_stack_peeking_opcodes
                    .iter()
                    .map(|op| (op.selector(), F::ONE))
                    .chain(iter::once((COL_CALL_STACK_TOP, -F::ONE))),
            );
        },
    );

    for (op, enter, kind, allocator) in [
        (
            Opcode::NewUtxo,
            Opcode::EnterConstructor,
            CoroutineKind::Utxo,
            COL_NEXT_UTXO_ID_BEFORE,
        ),
        (
            Opcode::Mint,
            Opcode::EnterMint,
            CoroutineKind::Token,
            COL_NEXT_TOKEN_ID_BEFORE,
        ),
    ] {
        b.with_tag(opcode_tag("allocate constructor target", op), |b| {
            visit_constructor_call(b, op, kind, allocator)
        });
        b.with_tag(opcode_tag("enter constructor constraints", enter), |b| {
            visit_enter_constructor(b, enter, kind)
        });
    }
    b.with_tag(
        opcode_tag(
            "receive constructor handle constraints",
            Opcode::ReceiveNewResourceHandle,
        ),
        visit_receive_new_resource_handle,
    );

    b.with_tag(
        opcode_tag("yield begin constraints", Opcode::YieldBegin),
        visit_yield_begin,
    );
    b.with_tag(
        opcode_tag("register method constraints", Opcode::RegisterMethod),
        visit_register_method,
    );
    b.with_tag(
        opcode_tag("return constraints", Opcode::Return),
        visit_return,
    );
    b.with_tag(
        opcode_tag(
            "resolve attach handles and claim detached token",
            Opcode::Attach,
        ),
        |b| {
            use layout::*;
            let op = Opcode::Attach;
            require_program_call_phase(b, op);
            require_phase_after(b, op, crate::ivc_state::CurrPhase::CallEnterPending);
            require_coroutine_kind(b, op, COL_CURR_BEFORE, CoroutineKind::Coord);
            require_coroutine_kind(b, op, COL_CALL_TARGET, CoroutineKind::Token);
            require_coroutine_kind(b, op, COL_RESOLVER_SECOND_VALUE, CoroutineKind::Utxo);
            require_equal(b, op, COL_RESOURCE_RESOLVER_ADDR_CID, COL_CURR_BEFORE);
            require_equal(b, op, COL_RESOURCE_RESOLVER_VALUE, COL_CALL_TARGET);
            require_equal(b, op, COL_ARGUMENT_ROOT[0], COL_RESOLVER_SECOND_VALUE);
        },
    );
    b.with_tag(
        opcode_tag(
            "bind destination handle in token callback",
            Opcode::EnterAttach,
        ),
        |b| {
            use layout::*;
            let op = Opcode::EnterAttach;
            require_phase_before(b, op, crate::ivc_state::CurrPhase::CallEnterPending);
            require_phase_after(b, op, crate::ivc_state::CurrPhase::Executing);
            require_coroutine_kind(b, op, COL_CURR_BEFORE, CoroutineKind::Token);
            require_equal(b, op, COL_RESOURCE_RESOLVER_ADDR_CID, COL_CURR_BEFORE);
            require_equal(
                b,
                op,
                COL_RESOURCE_RESOLVER_VALUE,
                COL_PENDING_VALUE_BEFORE[0],
            );
        },
    );
    b.with_tag(
        opcode_tag("call method constraints", Opcode::CallMethod),
        visit_call_method,
    );
    b.with_tag(
        opcode_tags(
            "current ABI membership",
            &[
                Opcode::RegisterMethod,
                Opcode::PreloadMethod,
                Opcode::CallMethod,
                Opcode::HasMethod,
            ],
        ),
        |b| {
            let op = Opcode::HasMethod;
            require_equal(b, op, COL_RESOURCE_RESOLVER_ADDR_CID, COL_CURR_BEFORE);
            require_utxo_index(b, op, COL_ABI_UTXO_INDEX, COL_RESOURCE_RESOLVER_VALUE);
            // Unwritten RAM cells are zero. Store generation + 1 so generation zero works too.
            let difference = [
                (COL_ABI_GENERATION_BEFORE, F::ONE),
                (COL_ONE, F::ONE),
                (layout::COL_MEMBERSHIP_VERSION, -F::ONE),
            ];
            b.push_gated_linear_zero(layout::COL_METHOD_APPEND, difference);
            b.push_gated_linear_zero(Opcode::CallMethod.selector(), difference);
            b.push_row(difference, [(layout::COL_METHOD_PRESENT, F::ONE)], []);
            b.push_row(
                difference,
                [(layout::COL_MEMBERSHIP_DIFF_INVERSE, F::ONE)],
                [
                    (op.selector(), F::ONE),
                    (layout::COL_METHOD_PRESENT, -F::ONE),
                ],
            );
        },
    );
    b.with_tag(
        opcode_tag("receive call result constraints", Opcode::ReceiveCallResult),
        visit_receive_call_result,
    );
    b.with_tag(
        opcode_tag("begin execution constraints", Opcode::BeginExecution),
        visit_begin_execution,
    );
    b.with_tag(
        opcode_tag("call coordinator constraints", Opcode::CallCoordinator),
        visit_call_coordinator,
    );
    b.with_tag(
        opcode_tag("enter call constraints", Opcode::EnterCall),
        visit_enter_call,
    );
    b.with_tag(
        opcode_tag("raise effect constraints", Opcode::RaiseEffect),
        visit_raise_effect,
    );
    b.with_tag(
        opcode_tag(
            "enter effect handler constraints",
            Opcode::EnterEffectHandler,
        ),
        visit_enter_effect_handler,
    );
    b.with_tag(
        opcode_tag("exit effect handler constraints", Opcode::ExitEffectHandler),
        visit_exit_effect_handler,
    );
    b.with_tag(
        opcode_tag("skip effect handler constraints", Opcode::SkipEffectHandler),
        visit_skip_effect_handler,
    );
    b.with_tag(
        opcode_tag("resume effect constraints", Opcode::ResumeEffect),
        visit_resume_effect,
    );

    instance_stack_constraints(&mut b);
    call_handoff_constraints(&mut b);
    effect_scope_constraints(&mut b);
    crate::commitment::constraints(&mut b);
    range_checks.push_constraints(&mut b, ConstraintScope::Always);

    let r1cs = builder.build(&column_registry)?;

    Ok(ApplicationRelation::new(r1cs, column_registry)?)
}

fn require_phase_before(
    b: &mut TaggedR1csBuilder<'_, ConstraintScope>,
    opcode: Opcode,
    phase: crate::ivc_state::CurrPhase,
) {
    b.push_gated_linear_zero(
        opcode.selector(),
        [
            (COL_CURR_PHASE_BEFORE, F::ONE),
            (COL_ONE, -F::new(phase.value() as u64)),
        ],
    );
}

fn require_phase_after(
    b: &mut TaggedR1csBuilder<'_, ConstraintScope>,
    opcode: Opcode,
    phase: crate::ivc_state::CurrPhase,
) {
    b.push_gated_linear_zero(
        opcode.selector(),
        [
            (COL_CURR_PHASE_AFTER, F::ONE),
            (COL_ONE, -F::new(phase.value() as u64)),
        ],
    );
}

fn phase_bits(column: usize) -> [usize; 4] {
    assert!(
        [COL_CURR_PHASE_BEFORE, COL_CURR_PHASE_AFTER].contains(&column),
        "this function should only be called on the phase columns"
    );

    let bits = range_check_layout()
        .bit_columns_for(column)
        .expect("phase column has decomposition bits");

    [bits.start, bits.start + 1, bits.start + 2, bits.start + 3]
}

fn coroutine_kind_bits(column: usize) -> [usize; 2] {
    let bits = range_check_layout()
        .bit_columns_for(column)
        .expect("packed coroutine ID column has decomposition bits");
    [bits.start, bits.start + 1]
}

fn require_coroutine_kind(
    b: &mut TaggedR1csBuilder<'_, ConstraintScope>,
    opcode: Opcode,
    column: usize,
    expected: CoroutineKind,
) {
    let [lo, hi] = coroutine_kind_bits(column);
    b.push_gated_linear_zero(
        opcode.selector(),
        [
            (lo, F::ONE),
            (hi, F::new(2)),
            (COL_ONE, -F::new(u64::from(expected.tag()))),
        ],
    );
}

fn require_equal(
    b: &mut TaggedR1csBuilder<'_, ConstraintScope>,
    opcode: Opcode,
    left: usize,
    right: usize,
) {
    b.push_gated_linear_zero(opcode.selector(), [(left, F::ONE), (right, -F::ONE)]);
}

pub(crate) fn require_utxo_index(
    b: &mut TaggedR1csBuilder<'_, ConstraintScope>,
    opcode: Opcode,
    index: usize,
    utxo: usize,
) {
    b.push_gated_linear_zero(
        opcode.selector(),
        [
            (utxo, F::ONE),
            (index, -F::new(4)),
            (COL_ONE, -F::new(u64::from(CoroutineKind::Utxo.tag()))),
        ],
    );
}

/// The transaction context, Coord(0), calls the entry script as Coord(1):
/// an ordinary frame push whose caller is the context, so the entry
/// coordinator's own EnterCall must match the statement's script and
/// arguments, and its Return pops straight back to the context.
///
/// The target comes from the coordinator allocator, as for CallCoordinator.
/// Fixing it here as well keeps the entry coordinator's identity local: input
/// handles are bound to the constant Coord(1) while loading.
fn visit_begin_execution(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    let opcode = Opcode::BeginExecution;
    let constant = |b: &mut TaggedR1csBuilder<'_, ConstraintScope>, column, value: F| {
        b.push_gated_linear_zero(opcode.selector(), [(column, F::ONE), (COL_ONE, -value)]);
    };
    constant(
        b,
        COL_CURR_BEFORE,
        crate::ivc_state::CoroutineId::Coord(0).field(),
    );
    constant(
        b,
        COL_CALL_TARGET,
        crate::ivc_state::CoroutineId::Coord(1).field(),
    );
    constant(b, COL_CALL_SP_BEFORE, F::ZERO);
    require_phase_before(b, opcode, crate::ivc_state::CurrPhase::Executing);
    require_phase_after(b, opcode, crate::ivc_state::CurrPhase::CallEnterPending);
}

/// A coordinator calls an imported script. Like the entry call, this pushes a
/// program frame holding the script identity and argument root for the
/// callee's EnterCall. The callee is a fresh instance on the runtime
/// invocation stack; it starts with no scopes of its own but inherits the
/// caller's visible effect chain, so its effects can reach the caller.
fn visit_call_coordinator(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    let opcode = Opcode::CallCoordinator;
    // UTXOs are leaves: only a coordinator can call a script.
    require_coroutine_kind(b, opcode, COL_CURR_BEFORE, CoroutineKind::Coord);
    require_program_call_phase(b, opcode);
    require_phase_after(b, opcode, crate::ivc_state::CurrPhase::CallEnterPending);
}

// The callee is a UTXO for a method call and a coordinator for a script call;
// either way the frame's identity and arguments must match its entry event.
fn visit_enter_call(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    require_phase_before(
        b,
        Opcode::EnterCall,
        crate::ivc_state::CurrPhase::CallEnterPending,
    );
    require_phase_after(b, Opcode::EnterCall, crate::ivc_state::CurrPhase::Executing);
}

fn visit_call_method(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    require_coroutine_kind(b, Opcode::CallMethod, COL_CURR_BEFORE, CoroutineKind::Coord);
    require_coroutine_kind(b, Opcode::CallMethod, COL_CALL_TARGET, CoroutineKind::Utxo);
    require_program_call_phase(b, Opcode::CallMethod);
    require_phase_after(
        b,
        Opcode::CallMethod,
        crate::ivc_state::CurrPhase::CallEnterPending,
    );
    require_equal(
        b,
        Opcode::CallMethod,
        COL_RESOURCE_RESOLVER_ADDR_CID,
        COL_CURR_BEFORE,
    );
    require_equal(
        b,
        Opcode::CallMethod,
        COL_RESOURCE_RESOLVER_VALUE,
        COL_CALL_TARGET,
    );
    require_utxo_index(b, Opcode::CallMethod, COL_ABI_UTXO_INDEX, COL_CALL_TARGET);
}

fn visit_return(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    // Bits 2 and 3 are both clear exactly for Executing,
    // ConstructorExecuting, and Registering.
    let phase_before = phase_bits(COL_CURR_PHASE_BEFORE);
    b.push_gated_linear_zero(
        Opcode::Return.selector(),
        [(phase_before[2], F::ONE), (phase_before[3], F::ONE)],
    );
    require_coroutine_kind(b, Opcode::Return, COL_CURR_AFTER, CoroutineKind::Coord);
    // A mint returns from a token coroutine on a constructor frame, so both flags are set.
    b.push_row(
        [(Opcode::Return.selector(), F::ONE)],
        [
            (coroutine_kind_bits(COL_CURR_BEFORE)[1], F::ONE),
            (COL_CALL_FRAME_CONSTRUCTOR, F::ONE),
            (layout::COL_CALL_TARGET_IS_ZERO, F::ONE),
        ],
        [(COL_UNIT_RETURN_WEIGHT, F::ONE)],
    );
    for limb in COL_RESULT_ROOT {
        b.push_row([(COL_UNIT_RETURN_WEIGHT, F::ONE)], [(limb, F::ONE)], []);
    }
    // A root return pops immediately. Other program returns leave their frame
    // live for ReceiveCallResult or ReceiveNewResourceHandle to consume.
    b.push_gated_linear_zero(
        Opcode::Return.selector(),
        [
            (COL_CALL_SP_AFTER, F::ONE),
            (COL_CALL_SP_BEFORE, -F::ONE),
            (layout::COL_CALL_TARGET_IS_ZERO, F::ONE),
        ],
    );
    let root_phase = F::new(crate::ivc_state::CurrPhase::Executing.value() as u64);
    let method_phase = F::new(crate::ivc_state::CurrPhase::CallResultPending.value() as u64);
    let constructor_phase =
        F::new(crate::ivc_state::CurrPhase::NewResourceHandlePending.value() as u64);
    // Start with the method receive phase, then select the root or constructor
    // phase using their mutually exclusive indicators.
    b.push_gated_linear_zero(
        Opcode::Return.selector(),
        [
            (COL_CURR_PHASE_AFTER, F::ONE),
            (COL_ONE, -method_phase),
            (layout::COL_CALL_TARGET_IS_ZERO, method_phase - root_phase),
            (COL_CALL_FRAME_CONSTRUCTOR, method_phase - constructor_phase),
        ],
    );
}

fn visit_register_method(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    require_coroutine_kind(
        b,
        Opcode::RegisterMethod,
        COL_CURR_BEFORE,
        CoroutineKind::Utxo,
    );
    // ConstructorExecuting (0001) and Registering (0011) differ only in bit 1.
    let phase_before = phase_bits(COL_CURR_PHASE_BEFORE);
    b.push_gated_linear_zero(
        Opcode::RegisterMethod.selector(),
        [(phase_before[0], F::ONE), (COL_ONE, -F::ONE)],
    );
    b.push_gated_linear_zero(
        Opcode::RegisterMethod.selector(),
        [(phase_before[2], F::ONE), (phase_before[3], F::ONE)],
    );
    require_phase_after(
        b,
        Opcode::RegisterMethod,
        crate::ivc_state::CurrPhase::Registering,
    );
    require_utxo_index(
        b,
        Opcode::RegisterMethod,
        COL_ABI_UTXO_INDEX,
        COL_CURR_BEFORE,
    );
}

fn visit_yield_begin(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    require_coroutine_kind(b, Opcode::YieldBegin, COL_CURR_BEFORE, CoroutineKind::Utxo);
    require_phase_before(
        b,
        Opcode::YieldBegin,
        crate::ivc_state::CurrPhase::Executing,
    );
    require_phase_after(
        b,
        Opcode::YieldBegin,
        crate::ivc_state::CurrPhase::Registering,
    );
    require_utxo_index(b, Opcode::YieldBegin, COL_ABI_UTXO_INDEX, COL_CURR_BEFORE);
    b.push_gated_linear_zero(
        Opcode::YieldBegin.selector(),
        [
            (COL_ABI_GENERATION_AFTER, F::ONE),
            (COL_ABI_GENERATION_BEFORE, -F::ONE),
            (COL_ONE, -F::ONE),
        ],
    );
}

fn visit_enter_constructor(
    b: &mut TaggedR1csBuilder<'_, ConstraintScope>,
    op: Opcode,
    kind: CoroutineKind,
) {
    require_coroutine_kind(b, op, COL_CURR_BEFORE, kind);
    require_phase_before(b, op, crate::ivc_state::CurrPhase::CtorEnterPending);
    require_phase_after(b, op, crate::ivc_state::CurrPhase::ConstructorExecuting);
}

fn visit_constructor_call(
    b: &mut TaggedR1csBuilder<'_, ConstraintScope>,
    op: Opcode,
    kind: CoroutineKind,
    allocator: usize,
) {
    require_coroutine_kind(b, op, COL_CURR_BEFORE, CoroutineKind::Coord);
    require_program_call_phase(b, op);
    require_phase_after(b, op, crate::ivc_state::CurrPhase::CtorEnterPending);
    b.push_gated_linear_zero(
        op.selector(),
        [
            (COL_CALL_TARGET, F::ONE),
            (allocator, -F::new(4)),
            (COL_ONE, -F::from_u32(kind.tag())),
        ],
    );
}

fn visit_receive_new_resource_handle(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    require_phase_before(
        b,
        Opcode::ReceiveNewResourceHandle,
        crate::ivc_state::CurrPhase::NewResourceHandlePending,
    );
    require_equal(
        b,
        Opcode::ReceiveNewResourceHandle,
        COL_CALL_TARGET,
        COL_CURR_BEFORE,
    );
    require_equal(
        b,
        Opcode::ReceiveNewResourceHandle,
        COL_CURR_PHASE_AFTER,
        COL_CALL_FRAME_SAVED_PHASE,
    );
    require_equal(
        b,
        Opcode::ReceiveNewResourceHandle,
        COL_RESOURCE_RESOLVER_ADDR_CID,
        COL_CURR_BEFORE,
    );
}

fn visit_receive_call_result(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    require_phase_before(
        b,
        Opcode::ReceiveCallResult,
        crate::ivc_state::CurrPhase::CallResultPending,
    );
    require_equal(
        b,
        Opcode::ReceiveCallResult,
        COL_CALL_TARGET,
        COL_CURR_BEFORE,
    );
    require_equal(
        b,
        Opcode::ReceiveCallResult,
        COL_CURR_PHASE_AFTER,
        COL_CALL_FRAME_SAVED_PHASE,
    );
}

fn visit_raise_effect(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    // Among reachable phases, bits 1 and 3 are both clear exactly for
    // Executing, ConstructorExecuting, and handler execution.
    let phase_before = phase_bits(COL_CURR_PHASE_BEFORE);
    b.push_gated_linear_zero(
        Opcode::RaiseEffect.selector(),
        [(phase_before[1], F::ONE), (phase_before[3], F::ONE)],
    );
    require_phase_after(
        b,
        Opcode::RaiseEffect,
        crate::ivc_state::CurrPhase::EffectHandlerPending,
    );
    require_equal(b, Opcode::RaiseEffect, COL_CALL_TARGET, COL_CURR_BEFORE);
}

fn visit_enter_effect_handler(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    require_phase_before(
        b,
        Opcode::EnterEffectHandler,
        crate::ivc_state::CurrPhase::EffectHandlerPending,
    );
    require_phase_after(
        b,
        Opcode::EnterEffectHandler,
        crate::ivc_state::CurrPhase::EffectHandlerExecuting,
    );
}

fn visit_exit_effect_handler(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    require_phase_before(
        b,
        Opcode::ExitEffectHandler,
        crate::ivc_state::CurrPhase::EffectHandlerExecuting,
    );
    require_phase_after(
        b,
        Opcode::ExitEffectHandler,
        crate::ivc_state::CurrPhase::EffectResumePending,
    );
}

fn visit_skip_effect_handler(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    let opcode = Opcode::SkipEffectHandler;
    require_phase_before(b, opcode, crate::ivc_state::CurrPhase::EffectHandlerPending);
    require_phase_after(b, opcode, crate::ivc_state::CurrPhase::EffectHandlerPending);
}

fn visit_resume_effect(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    require_phase_before(
        b,
        Opcode::ResumeEffect,
        crate::ivc_state::CurrPhase::EffectResumePending,
    );
    require_equal(
        b,
        Opcode::ResumeEffect,
        COL_CURR_PHASE_AFTER,
        COL_CALL_FRAME_SAVED_PHASE,
    );
}

// Executing (0) and EffectHandlerExecuting (4) differ only in bit 2.
fn require_program_call_phase(b: &mut TaggedR1csBuilder<'_, ConstraintScope>, opcode: Opcode) {
    let bits = phase_bits(COL_CURR_PHASE_BEFORE);
    b.push_gated_linear_zero(
        opcode.selector(),
        [(bits[0], F::ONE), (bits[1], F::ONE), (bits[3], F::ONE)],
    );
}

/// Match each argument across instance-local handle tables.
fn resource_handoff(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    use layout::*;
    let kinds = range_check_layout()
        .bit_columns_for(COL_CALL_RESOURCE_KINDS)
        .unwrap()
        .start;
    let begin = COL_SEL_BEGIN_EXECUTION;
    let call = COL_SEL_CALL_COORDINATOR;
    let ret = COL_SEL_RETURN;
    let enter = COL_SEL_ENTER_CALL;
    let receive = COL_SEL_RECEIVE_CALL_RESULT;
    let pad = COL_SEL_PADDING;
    let senders = [(call, F::ONE), (ret, F::ONE)];
    let receivers = [(enter, F::ONE), (receive, F::ONE)];
    for i in 0..4 {
        let lo = kinds + 2 * i;
        let hi = lo + 1;
        let active = [(lo, F::ONE), (hi, F::ONE)];
        // 11 is not a valid combination
        b.push_row([(lo, F::ONE)], [(hi, F::ONE)], []);
        if i > 0 {
            b.push_row(
                active,
                [(COL_ONE, F::ONE), (lo - 2, -F::ONE), (hi - 2, -F::ONE)],
                [],
            );
        }
        if i == 1 {
            b.push_row([(ret, F::ONE), (receive, F::ONE)], active, []);
        }
        b.push_row(
            [(COL_ONE, F::ONE), (lo, -F::ONE), (hi, -F::ONE)],
            [(COL_CALL_HANDLE[i], F::ONE)],
            [],
        );
        let read = COL_CALL_HANDLE_READ[i];
        let write = COL_CALL_HANDLE_WRITE[i];
        b.push_row(active, senders, [(read, F::ONE)]);
        b.push_row(active, receivers, [(write, F::ONE)]);
        if i == 0 {
            let [curr_lo, curr_hi] = coroutine_kind_bits(COL_CURR_BEFORE);
            b.push_row([(read, F::ONE)], [(curr_lo, F::ONE), (curr_hi, F::ONE)], []);
        }
        let id = COL_CALL_RESOURCE_ID[i];
        b.push_row(
            [(COL_ONE, F::ONE), (lo, -F::ONE), (hi, -F::ONE)],
            [(id, F::ONE)],
            [],
        );
        let [tag_lo, tag_hi] = coroutine_kind_bits(id);
        for (bit, tag) in [(lo, tag_lo), (hi, tag_hi)] {
            b.push_row(
                [(read, F::ONE), (write, F::ONE)],
                [(tag, F::ONE), (bit, -F::ONE)],
                [],
            );
        }
        let before = COL_PENDING_RESOURCES_BEFORE[i];
        let after = COL_PENDING_RESOURCES_AFTER[i];
        // Transaction IO hands off resolved IDs on BeginExecution. On
        // CallCoordinator and Return, the sender's resolver entries supply
        // them and are unbound, since the handles move to the callee or the
        // caller.
        b.push_row(senders, [(after, F::ONE), (id, -F::ONE)], []);
        b.push_row(receivers, [(id, F::ONE), (before, -F::ONE)], []);
        b.push_row(
            [
                (COL_ONE, F::ONE),
                (call, -F::ONE),
                (ret, -F::ONE),
                (begin, -F::ONE),
                (pad, -F::ONE),
            ],
            [(after, F::ONE)],
            [],
        );
    }
}

/// A program call, a return and a handler exit each hand values to the step
/// that must follow them: the pending phase admits only the matching entry,
/// receive or resume. The values travel in carried registers, not in the call
/// frame. Every other step keeps the registers, so host steps and padding may
/// sit in between.
fn call_handoff_constraints(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    use Opcode::*;
    use layout::{
        COL_ARGUMENT_ROOT, COL_METHOD_HASH_VALUE, COL_PENDING_METHOD_AFTER,
        COL_PENDING_METHOD_BEFORE, COL_PENDING_VALUE_AFTER, COL_PENDING_VALUE_BEFORE,
    };
    // Entry must match the caller's method selector or contract-specific script or constructor hash.
    let argument_writers = [
        Attach,
        CallMethod,
        CallCoordinator,
        BeginExecution,
        NewUtxo,
        Mint,
    ];
    let result_writers = [Return, ExitEffectHandler];
    let callee_identity_writers = [CallMethod, CallCoordinator, BeginExecution, NewUtxo, Mint];
    // Padding keeps every carried column through its own rule.
    let keepers = |writers: &[Opcode]| {
        selector_sum(
            Opcode::all()
                .into_iter()
                .filter(|op| *op != Padding && !writers.contains(op)),
        )
    };
    let equal = |b: &mut TaggedR1csBuilder<'_, ConstraintScope>,
                 selectors: Vec<(usize, F)>,
                 left: usize,
                 right: usize| {
        b.push_row(selectors, [(left, F::ONE), (right, -F::ONE)], []);
    };
    b.with_tag(always("call hand-off registers"), |b| {
        let value_keepers = keepers(&[argument_writers.as_slice(), &result_writers].concat());
        for i in 0..4 {
            let after = COL_PENDING_VALUE_AFTER[i];
            equal(
                b,
                selector_sum(argument_writers),
                after,
                COL_ARGUMENT_ROOT[i],
            );
            equal(b, selector_sum(result_writers), after, COL_RESULT_ROOT[i]);
            equal(b, value_keepers.clone(), after, COL_PENDING_VALUE_BEFORE[i]);
        }
        let identity_keepers = keepers(&callee_identity_writers);
        for i in 0..8 {
            let after = COL_PENDING_METHOD_AFTER[i];
            equal(
                b,
                selector_sum(callee_identity_writers),
                after,
                COL_METHOD_HASH_VALUE[i],
            );
            equal(
                b,
                identity_keepers.clone(),
                after,
                COL_PENDING_METHOD_BEFORE[i],
            );
        }
    });
    b.with_tag(
        always("coordinator resource argument handoff"),
        resource_handoff,
    );
    let argument_readers = [EnterCall, EnterConstructor, EnterMint];
    let callee_identity_readers = argument_readers;
    let result_readers = [ReceiveCallResult, ResumeEffect];
    b.with_tag(
        opcode_tags("entry takes the caller's argument", &argument_readers),
        |b| {
            for i in 0..4 {
                let before = COL_PENDING_VALUE_BEFORE[i];
                equal(
                    b,
                    selector_sum(argument_readers),
                    COL_ARGUMENT_ROOT[i],
                    before,
                );
            }
        },
    );
    b.with_tag(
        opcode_tags("caller takes the callee's result", &result_readers),
        |b| {
            for i in 0..4 {
                let before = COL_PENDING_VALUE_BEFORE[i];
                equal(b, selector_sum(result_readers), COL_RESULT_ROOT[i], before);
            }
        },
    );
    b.with_tag(
        opcode_tags("entry takes the called identity", &callee_identity_readers),
        |b| {
            for i in 0..8 {
                let before = COL_PENDING_METHOD_BEFORE[i];
                equal(
                    b,
                    selector_sum(callee_identity_readers),
                    COL_METHOD_HASH_VALUE[i],
                    before,
                );
            }
        },
    );
}

fn instance_stack_constraints(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    use layout::*;
    b.with_tag(always("runtime invocation stack"), |b| {
        b.push_linear_zero(
            selector_sum(Opcode::all().into_iter().filter(Opcode::pushes_instance))
                .into_iter()
                .chain([(COL_INSTANCE_PUSH, -F::ONE)]),
        );
        b.push_linear_zero([
            (COL_INSTANCE_POP, F::ONE),
            (COL_SEL_RECEIVE_NEW_RESOURCE_HANDLE, -F::ONE),
            (COL_SEL_RECEIVE_CALL_RESULT, -F::ONE),
        ]);
        b.push_linear_zero([
            (COL_INSTANCE_DEPTH_AFTER, F::ONE),
            (COL_INSTANCE_DEPTH_BEFORE, -F::ONE),
            (COL_INSTANCE_PUSH, -F::ONE),
            (COL_INSTANCE_POP, F::ONE),
        ]);
    });
}

/// Explicit `try` scopes as a cactus stack: an append-only arena of nodes
/// linked by parent, a visible head, and a count of the scopes the current
/// invocation pushed. Mirrors the Quint `effect_arena`/`effect_head`/
/// `effect_local_depth` state, with the head encoded as node id + 1.
fn effect_scope_constraints(b: &mut TaggedR1csBuilder<'_, ConstraintScope>) {
    use layout::*;
    let except = |excluded: &[Opcode]| {
        selector_sum(
            Opcode::all()
                .into_iter()
                .filter(|op| *op != Opcode::Padding && !excluded.contains(op)),
        )
    };
    let push = Opcode::PushEffectHandlerFrame;
    let add = Opcode::AddEffectHandler;
    let pop = Opcode::PopEffectHandlerFrame;
    let skip = Opcode::SkipEffectHandler;
    let enter = Opcode::EnterEffectHandler;
    let exit = Opcode::ExitEffectHandler;

    let guest_ops = [
        push,
        add,
        pop,
        Opcode::AssertSignedBy,
        Opcode::Upcast,
        Opcode::HasMethod,
        Opcode::DeclareType,
        Opcode::HasType,
        Opcode::Downcast,
    ];
    b.with_tag(
        opcode_tags("host operations within a live guest body", &guest_ops),
        |b| {
            // Allowed: Executing, ConstructorExecuting, Registering and
            // EffectHandlerExecuting. Bit 3 rejects the receive/effect pending
            // phases; bits 1 and 2 together reject the entry-pending ones.
            let bits = phase_bits(COL_CURR_PHASE_BEFORE);
            b.push_row(
                [(bits[1], F::ONE)],
                [(bits[2], F::ONE)],
                [(COL_PHASE_BEFORE_BITS_1_AND_2, F::ONE)],
            );
            b.push_row(
                selector_sum(guest_ops),
                [(bits[3], F::ONE), (COL_PHASE_BEFORE_BITS_1_AND_2, F::ONE)],
                [],
            );
            // The body keeps running: a mutation cannot fake a handler
            // exit or any other phase change.
            b.push_row(
                selector_sum(guest_ops),
                [
                    (COL_CURR_PHASE_AFTER, F::ONE),
                    (COL_CURR_PHASE_BEFORE, -F::ONE),
                ],
                [],
            );
        },
    );

    b.with_tag(opcode_tags("effect arena allocation", &[push]), |b| {
        b.push_linear_zero([
            (COL_EFFECT_ARENA_LEN_AFTER, F::ONE),
            (COL_EFFECT_ARENA_LEN_BEFORE, -F::ONE),
            (push.selector(), -F::ONE),
        ]);
        // The fresh node becomes the head; the parent port links the old one.
        require_equal(b, push, COL_EFFECT_HEAD_AFTER, COL_EFFECT_ARENA_LEN_AFTER);
    });

    b.with_tag(
        opcode_tags("effect scope reads", &[pop, skip, enter, add]),
        |b| {
            // Pop, skip and entry all move the head to the read node's parent.
            b.push_linear_zero(
                selector_sum([pop, skip, enter])
                    .into_iter()
                    .chain([(COL_EFFECT_SCOPE_READ, -F::ONE)]),
            );
            // Registration lookups: add writes 1, entry must read 1, skip 0.
            b.push_linear_zero(
                selector_sum([add, enter])
                    .into_iter()
                    .chain([(COL_EFFECT_REGISTERED, -F::ONE)]),
            );
            // Search steps need a nonzero head. On other opcodes, the inverse
            // must be zero when the head is nonzero; a zero head leaves it free.
            b.push_row(
                [(COL_EFFECT_HEAD_BEFORE, F::ONE)],
                [(COL_EFFECT_HEAD_INVERSE, F::ONE)],
                selector_sum([skip, enter]),
            );
            // Only scopes this invocation pushed may be mutated.
            b.push_row(
                [(COL_EFFECT_DEPTH_BEFORE, F::ONE)],
                [(COL_EFFECT_DEPTH_INVERSE, F::ONE)],
                selector_sum([add, pop]),
            );
        },
    );

    b.with_tag(opcode_tags("effect head transition", &[exit]), |b| {
        b.push_row(
            except(&[push, pop, skip, enter, exit]),
            [
                (COL_EFFECT_HEAD_AFTER, F::ONE),
                (COL_EFFECT_HEAD_BEFORE, -F::ONE),
            ],
            [],
        );
        // Handler exit restores the raiser's head.
        require_equal(
            b,
            exit,
            COL_EFFECT_HEAD_AFTER,
            COL_CALL_FRAME_SAVED_EFFECT_HEAD,
        );
    });

    let fresh = [
        Opcode::NewUtxo,
        Opcode::Mint,
        Opcode::Attach,
        Opcode::CallMethod,
        Opcode::CallCoordinator,
        enter,
    ];
    let restoring = [Opcode::Return, exit];
    let balanced = [Opcode::Return, Opcode::YieldBegin, exit];
    b.with_tag(
        opcode_tags(
            "local effect depth",
            &[
                push,
                pop,
                Opcode::NewUtxo,
                Opcode::Mint,
                Opcode::Attach,
                Opcode::CallMethod,
                Opcode::CallCoordinator,
                enter,
                Opcode::Return,
                Opcode::YieldBegin,
                exit,
            ],
        ),
        |b| {
            b.push_row(
                except(
                    &[push, pop]
                        .iter()
                        .chain(&fresh)
                        .chain(&restoring)
                        .copied()
                        .collect::<Vec<_>>(),
                ),
                [
                    (COL_EFFECT_DEPTH_AFTER, F::ONE),
                    (COL_EFFECT_DEPTH_BEFORE, -F::ONE),
                ],
                [],
            );
            for (op, delta) in [(push, F::ONE), (pop, -F::ONE)] {
                b.push_gated_linear_zero(
                    op.selector(),
                    [
                        (COL_EFFECT_DEPTH_AFTER, F::ONE),
                        (COL_EFFECT_DEPTH_BEFORE, -F::ONE),
                        (COL_ONE, -delta),
                    ],
                );
            }
            b.push_row(selector_sum(fresh), [(COL_EFFECT_DEPTH_AFTER, F::ONE)], []);
            b.push_row(
                selector_sum(restoring),
                [
                    (COL_EFFECT_DEPTH_AFTER, F::ONE),
                    (COL_CALL_FRAME_SAVED_EFFECT_DEPTH, -F::ONE),
                ],
                [],
            );
            b.push_row(
                selector_sum(balanced),
                [(COL_EFFECT_DEPTH_BEFORE, F::ONE)],
                [],
            );
        },
    );

    // Every push saves what the frame's consumer restores: the caller's phase
    // on Receive* and resume, its effect context on return and handler exit.
    b.with_tag(always("call frames save the caller's context"), |b| {
        for (saved, current) in [
            (COL_CALL_FRAME_SAVED_PHASE, COL_CURR_PHASE_BEFORE),
            (COL_CALL_FRAME_SAVED_EFFECT_HEAD, COL_EFFECT_HEAD_BEFORE),
            (COL_CALL_FRAME_SAVED_EFFECT_DEPTH, COL_EFFECT_DEPTH_BEFORE),
        ] {
            b.push_gated_linear_zero(COL_CALL_STACK_PUSH, [(saved, F::ONE), (current, -F::ONE)]);
        }
    });
}
