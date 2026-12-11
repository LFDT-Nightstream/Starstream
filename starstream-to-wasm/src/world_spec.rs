//! This module expresses the [Starstream WIT world spec][wit-worlds]
//! in a format for the compiler's consumption.
//!
//! Functions which are explicitly imported need not be described here.
//!
//! [wit-worlds]: https://starstream.nightstream.dev/wit-worlds

use std::{collections::BTreeMap, rc::Rc};

use starstream_types::{AbiType, Identifier, NameId, Type, TypedFunctionParam};
use wasm_encoder::{FuncType, InstanceType, ValType};

use crate::{
    Compiler,
    component_abi::{ComponentAbiType, Resource},
    component_encoder::TypeBuilder,
    to_kebab_case,
};

/// Builtins imported from `starstream:std/builtins` and friends.
#[derive(Default)]
pub struct Builtins {
    pub has_method: Option<u32>,
    pub utxo_attach: Option<u32>,
    pub utxo_detach: Option<u32>,
    /// Return slot of `utxo_detach`.
    pub utxo_detach_slot: Option<u32>,
    pub utxo_drop: Option<u32>,

    pub utxo_context_resource: Option<Rc<Resource>>,
    pub utxo_context_drop: Option<u32>,
    pub resume: Option<u32>,
    pub implements_method: Option<u32>,

    pub push_effect_handler_frame: Option<u32>,
    pub add_effect_handler: Option<u32>,
    pub pop_effect_handler_frame: Option<u32>,

    coroutine_id_self_raw: u32,
    coroutine_id_self: Option<u32>,
}

impl Compiler {
    /// Implicit `starstream:std/builtin` import.
    pub fn import_builtin(&mut self, detach: bool) {
        let module = "starstream:std/builtin";
        if self.world_type.has_imported(module) {
            return;
        }
        let mut builtin = TypeBuilder::new_interface(&self.world_type);

        // `resource utxo`
        let utxo_resource = builtin.fresh_resource("utxo", "s-utxo");
        let utxo_type = Rc::new(ComponentAbiType::Borrow {
            resource: utxo_resource.clone(),
        });
        self.star_to_component
            .insert(Type::UtxoAny, utxo_type.clone());
        self.builtins.utxo_drop = Some(self.import_function(
            module,
            "[resource-drop]utxo",
            &FuncType::new([ValType::I32], []),
        ));
        self.builtins.has_method = Some(self.import_function(
            module,
            "[method]utxo.has-method",
            &FuncType::new(
                [
                    ValType::I32,
                    ValType::I64,
                    ValType::I64,
                    ValType::I64,
                    ValType::I64,
                ],
                [ValType::I32],
            ),
        ));
        let u64_ty = Rc::new(ComponentAbiType::U64);
        let u64_4tuple = Rc::new(ComponentAbiType::Tuple {
            fields: vec![u64_ty; 4],
        });
        builtin.export_fn_2(
            "[method]utxo.has-method",
            [("self", utxo_type.clone()), ("hash", u64_4tuple.clone())],
            Some(&Rc::new(ComponentAbiType::Bool)),
        );

        // `resource token`
        let token_resource = builtin.fresh_resource("token", "s-token");
        self.star_to_component.insert(
            Type::TokenAny,
            Rc::new(ComponentAbiType::Borrow {
                resource: token_resource.clone(),
            }),
        );
        let token_type = Rc::new(ComponentAbiType::Own {
            resource: token_resource,
        });

        // Token attaching.
        self.builtins.utxo_attach = Some(self.import_function(
            module,
            "[method]utxo.attach",
            &FuncType::new([ValType::I32, ValType::I32], []),
        ));
        builtin.export_fn_2(
            "[method]utxo.attach",
            [("self", utxo_type.clone()), ("t", token_type.clone())],
            None,
        );
        if detach {
            let token_option = Rc::new(ComponentAbiType::Option { inner: token_type });
            self.builtins.utxo_detach = Some(self.import_function(
                module,
                "[method]utxo.detach",
                &FuncType::new([ValType::I32, ValType::I32], []),
            ));
            self.builtins.utxo_detach_slot = Some(self.alloc_static(8, 4));
            builtin.export_fn_2(
                "[method]utxo.detach",
                [("self", utxo_type.clone())],
                Some(&token_option),
            );
        }

        // Effect handling.
        self.builtins.push_effect_handler_frame = Some(self.import_function(
            module,
            "push-effect-handler-frame",
            &FuncType::new([ValType::I32], []),
        ));
        builtin.export_fn_2(
            "push-effect-handler-frame",
            [("frame-id", Rc::new(ComponentAbiType::U32))],
            None,
        );

        self.builtins.add_effect_handler = Some(self.import_function(
            module,
            "add-effect-handler",
            &FuncType::new([ValType::I64; 4], []),
        ));
        builtin.export_fn_2("add-effect-handler", [("hash", u64_4tuple.clone())], None);

        self.builtins.pop_effect_handler_frame =
            Some(self.import_function(module, "pop-effect-handler-frame", &FuncType::new([], [])));
        builtin.export_fn_2("pop-effect-handler-frame", [], None);

        // Same-contract assertion.
        let assert_this_contract = self.import_function(
            module,
            "assert-coordination-script-is-from-this-contract",
            &FuncType::new([], []),
        );
        builtin.export_fn_2("assert-coordination-script-is-from-this-contract", [], None);
        self.callables.insert(
            NameId::ASSERT_COORDINATION_SCRIPT_IS_FROM_THIS_CONTRACT,
            assert_this_contract,
        );

        // Finish.
        self.world_type.import_interface(module, &builtin);
    }

    /// Implicit `starstream:std/utxo-context` import.
    pub fn import_utxo_context(&mut self) {
        let name = "starstream:std/utxo-context";
        if self.world_type.has_imported(name) {
            return;
        }

        let mut utxo_context = TypeBuilder::new_interface(&self.world_type);

        let utxo_context_resource = utxo_context.fresh_resource("utxo-context", "s-utxo-context");
        self.builtins.utxo_context_resource = Some(utxo_context_resource.clone());
        let utxo_context_type = Rc::new(ComponentAbiType::Borrow {
            resource: utxo_context_resource,
        });
        self.builtins.utxo_context_drop = Some(self.import_function(
            name,
            "[resource-drop]utxo-context",
            &FuncType::new([ValType::I32], []),
        ));

        self.builtins.resume = Some(self.import_function(
            name,
            "[method]utxo-context.resume",
            &FuncType::new([ValType::I32], []),
        ));
        utxo_context.export_fn_2(
            "[method]utxo-context.resume",
            [("self", utxo_context_type.clone())],
            None,
        );

        self.builtins.implements_method = Some(self.import_function(
            name,
            "[method]utxo-context.implements-method",
            &FuncType::new(
                [
                    ValType::I32,
                    ValType::I64,
                    ValType::I64,
                    ValType::I64,
                    ValType::I64,
                ],
                [],
            ),
        ));
        let u64_ty = Rc::new(ComponentAbiType::U64);
        let tuple = Rc::new(ComponentAbiType::Tuple {
            fields: vec![u64_ty; 4],
        });
        utxo_context.export_fn_2(
            "[method]utxo-context.implements-method",
            [("self", utxo_context_type.clone()), ("hash", tuple)],
            None,
        );

        self.builtins.coroutine_id_self_raw = self.import_function(
            name,
            "[method]utxo-context.coroutine-id-self-seed0",
            &FuncType::new([ValType::I32], [ValType::I64]),
        );
        utxo_context.export_fn_2(
            "[method]utxo-context.coroutine-id-self-seed0",
            [("self", utxo_context_type.clone())],
            Some(&Rc::new(ComponentAbiType::U64)),
        );
        self.import_function(
            name,
            "[method]utxo-context.coroutine-id-self-seed1",
            &FuncType::new([ValType::I32], [ValType::I64]),
        );
        utxo_context.export_fn_2(
            "[method]utxo-context.coroutine-id-self-seed1",
            [("self", utxo_context_type.clone())],
            Some(&Rc::new(ComponentAbiType::U64)),
        );
        self.import_function(
            name,
            "[method]utxo-context.coroutine-id-self-seed2",
            &FuncType::new([ValType::I32], [ValType::I64]),
        );
        utxo_context.export_fn_2(
            "[method]utxo-context.coroutine-id-self-seed2",
            [("self", utxo_context_type.clone())],
            Some(&Rc::new(ComponentAbiType::U64)),
        );
        self.import_function(
            name,
            "[method]utxo-context.coroutine-id-self-seed3",
            &FuncType::new([ValType::I32], [ValType::I64]),
        );
        utxo_context.export_fn_2(
            "[method]utxo-context.coroutine-id-self-seed3",
            [("self", utxo_context_type.clone())],
            Some(&Rc::new(ComponentAbiType::U64)),
        );
        self.import_function(
            name,
            "[method]utxo-context.coroutine-id-self-index",
            &FuncType::new([ValType::I32], [ValType::I32]),
        );
        utxo_context.export_fn_2(
            "[method]utxo-context.coroutine-id-self-index",
            [("self", utxo_context_type.clone())],
            Some(&Rc::new(ComponentAbiType::U32)),
        );

        self.world_type.import_interface(name, &utxo_context);
    }

    /// Declare an event per spec.
    pub fn declare_event(
        &mut self,
        imported_interfaces: &mut BTreeMap<String, TypeBuilder<InstanceType>>,
        abi_name: &Identifier,
        event_name: &Identifier,
        params: &[TypedFunctionParam],
    ) -> u32 {
        let mut core_params = Vec::with_capacity(16);
        for p in params {
            _ = self.star_to_core_types(event_name.span, &mut core_params, &p.ty);
        }

        let interface = format!("starstream:events/{}", to_kebab_case(abi_name.as_str()));
        let kebab = to_kebab_case(event_name.as_str());

        // Core import
        let func_idx = self.import_function(
            &interface,
            &kebab,
            &FuncType::new(core_params.iter().copied(), std::iter::empty()),
        );

        // Component import
        let sig = self.star_to_component_signature(None, params, &Type::Unit);
        imported_interfaces
            .entry(interface)
            .or_insert_with(|| TypeBuilder::new_interface(&self.world_type))
            .export_fn(&kebab, &sig);

        func_idx
    }

    /// Declare an effect per spec.
    pub fn declare_effect(
        &mut self,
        imported_interfaces: &mut BTreeMap<String, TypeBuilder<InstanceType>>,
        abi_name: &Identifier,
        effect_name: &Identifier,
        params: &[TypedFunctionParam],
        result: &Type,
    ) -> u32 {
        let mut core_params = Vec::with_capacity(16);
        for p in params {
            _ = self.star_to_core_types(effect_name.span, &mut core_params, &p.ty);
        }
        let mut core_results = Vec::new();
        _ = self.star_to_core_types(effect_name.span, &mut core_results, result);

        let interface = format!("starstream:effects/{}", to_kebab_case(abi_name.as_str()));
        let kebab = to_kebab_case(effect_name.as_str());

        // Core import
        let func_idx = self.import_function(
            &interface,
            &kebab,
            &FuncType::new(core_params.iter().copied(), core_results),
        );

        // Component import
        let sig = self.star_to_component_signature(None, params, result);
        imported_interfaces
            .entry(interface)
            .or_insert_with(|| TypeBuilder::new_interface(&self.world_type))
            .export_fn(&kebab, &sig);

        func_idx
    }

    pub fn declare_dynamic_method(
        &mut self,
        imported_interfaces: &mut BTreeMap<String, TypeBuilder<InstanceType>>,
        _abi_ty: &AbiType,
        method_name: &Identifier,
        params: &[TypedFunctionParam],
        result: &Type,
    ) -> u32 {
        let mut core_params = Vec::with_capacity(16);
        _ = self.star_to_core_types(method_name.span, &mut core_params, &Type::UtxoAny);
        for p in params {
            _ = self.star_to_core_types(p.ty_span, &mut core_params, &p.ty);
        }
        let mut core_results = Vec::new();
        _ = self.star_to_core_types(method_name.span, &mut core_results, result);

        let interface = "starstream:contract/dynamic-utxo";
        let kebab = to_kebab_case(method_name.as_str());

        // Core import
        let func_idx = self.import_function(
            interface,
            &kebab,
            &FuncType::new(core_params.iter().copied(), core_results),
        );

        // Component import
        let sig = self.star_to_component_signature(Some(&Type::UtxoAny), params, result);
        imported_interfaces
            .entry(interface.to_owned())
            .or_insert_with(|| TypeBuilder::new_interface(&self.world_type))
            .export_fn(&kebab, &sig);

        func_idx
    }

    pub fn get_or_create_coroutine_id_self(&mut self) -> u32 {
        if let Some(idx) = self.builtins.coroutine_id_self {
            return idx;
        }

        let mut code = wasm_encoder::Function::new_with_locals_types([]);
        let mut sink = code.instructions();
        sink.global_get(self.context_global.unwrap());
        sink.call(self.builtins.coroutine_id_self_raw);
        sink.global_get(self.context_global.unwrap());
        sink.call(self.builtins.coroutine_id_self_raw + 1);
        sink.global_get(self.context_global.unwrap());
        sink.call(self.builtins.coroutine_id_self_raw + 2);
        sink.global_get(self.context_global.unwrap());
        sink.call(self.builtins.coroutine_id_self_raw + 3);
        sink.global_get(self.context_global.unwrap());
        sink.call(self.builtins.coroutine_id_self_raw + 4);
        sink.end();
        let idx = self.add_function(
            &FuncType::new(
                [],
                [
                    ValType::I64,
                    ValType::I64,
                    ValType::I64,
                    ValType::I64,
                    ValType::I32,
                ],
            ),
            code.into_raw_body(),
        );
        self.builtins.coroutine_id_self = Some(idx);
        idx
    }
}
