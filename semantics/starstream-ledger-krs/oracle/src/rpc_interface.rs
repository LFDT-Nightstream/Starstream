//! Live native oracle for `starstream-ledger-krs:rpc-interface`.
//!
//! Encodes the KRS `List<UtxoInstance>` inventory into a real Wasm Component
//! binary using `wasm-encoder`, submits it to an in-process `Ledger::handle_http`
//! (`Publish`), and reads back the derived WIT interfaces via `GET /rpc?index=i`
//! (`wit::utxo_wits` -> `wit_component::decode`).

use std::collections::BTreeSet;

use anyhow::{Context as _, anyhow, bail};
use ed25519_dalek::SigningKey;
use http::StatusCode;
use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_ledger::{Fund, Publish, TransactionOutput};
use wasm_encoder::{
    ComponentBuilder, ComponentExportKind, ComponentTypeRef, ComponentValType, InstanceType,
    PrimitiveValType, TypeBounds,
};

use crate::common::{
    could_not_apply, encode_fund_envelope, encode_publish_envelope, final_answer,
    genesis_coroutine_id, get_path, new_ledger, parse_i128, parse_list_entries, post_cose,
    rejected_answer, unwrap_variant, wit_wasm_to_rpc_instance,
};

pub async fn evaluate(inputs: &Value) -> anyhow::Result<Value> {
    let instances = parse_list_entries(&inputs["instances"])?;

    let mut instance_names = Vec::with_capacity(instances.len());
    let wasm = match encode_component(instances, &mut instance_names) {
        Ok(wasm) => wasm,
        Err(err) => {
            return Ok(could_not_apply(format!(
                "failed to encode component: {err:#}"
            )));
        }
    };

    let digest: [u8; 32] = Sha256::digest(&wasm).into();
    let admin = SigningKey::from_bytes(&[0x42; 32]);
    let admin_pk = admin.verifying_key();

    // Seed one genesis output per exported UTXO instance so GET /rpc?index=i
    // returns the WIT derived by `starstream_ledger::server::wit::utxo_wits`.
    let genesis: Vec<TransactionOutput> = instance_names
        .iter()
        .enumerate()
        .map(|(index, name)| TransactionOutput {
            contract: digest,
            instance: name.clone().into_boxed_str(),
            methods: BTreeSet::new(),
            storage: Box::new([]),
            state: Vec::new(),
            input: None,
            coroutine: genesis_coroutine_id(index),
        })
        .collect();

    let ledger = new_ledger(admin_pk, genesis);

    // Fund the publisher account with enough balance to cover the Publish envelope.
    let fund_env = encode_fund_envelope(
        std::slice::from_ref(&admin),
        Fund {
            nonce: 1,
            account: admin_pk.to_bytes(),
            amount: 1_048_576,
        },
    )?;
    let (status, body) = post_cose(&ledger, fund_env).await?;
    if status != StatusCode::OK {
        bail!("oracle setup Fund failed ({status}): {body}");
    }

    // Publish the encoded component through Ledger::handle_http.
    let publish_env = encode_publish_envelope(
        &admin,
        Publish {
            nonce: 1,
            wasm: wasm.into_boxed_slice(),
        },
    )?;
    let (status, body) = post_cose(&ledger, publish_env).await?;
    if status == StatusCode::CREATED {
        let mut derived = Vec::with_capacity(instance_names.len());
        for (idx, name) in instance_names.iter().enumerate() {
            let (st, wit_wasm) = get_path(
                &ledger,
                &format!("/rpc?index={idx}"),
                Some("application/wasm"),
            )
            .await?;
            if st != StatusCode::OK {
                bail!(
                    "GET /rpc?index={idx} failed ({st}): {}",
                    String::from_utf8_lossy(&wit_wasm)
                );
            }
            derived.push(wit_wasm_to_rpc_instance(name, &wit_wasm)?);
        }
        return Ok(final_answer(json!({
            "rpc": {"Derived": {"instances": derived}},
            "functions": [],
            "interfaces": [],
        })));
    }

    if status == StatusCode::BAD_REQUEST {
        if let Some(rejected) = classify_wit_error(&body) {
            return Ok(rejected);
        }
        return Ok(could_not_apply(format!(
            "native ledger rejected component outside WIT policy: {body}"
        )));
    }

    bail!("unexpected Publish status ({status}): {body}")
}

/// Classify an error body from `PublishPostError::Wit` (which formats errors from
/// `starstream_ledger::server::wit::utxo_wits`).
pub fn classify_wit_error(body: &str) -> Option<Value> {
    let msg = body.strip_prefix("failed to build contract WIT: ")?;
    if msg.ends_with(" is asynchronous") {
        Some(rejected_answer(
            "crate::rpc_interface::rejected_async",
            "asynchronous",
        ))
    } else if msg.ends_with(" has an unsupported type") {
        Some(rejected_answer(
            "crate::rpc_interface::rejected_parameter",
            "unsupported-parameter",
        ))
    } else if msg.ends_with(" has an unsupported result type") {
        Some(rejected_answer(
            "crate::rpc_interface::rejected_result",
            "unsupported-result",
        ))
    } else {
        None
    }
}

/// Encode a `List<UtxoInstance>` into a valid Wasm component binary that exports
/// each UTXO instance with its `"utxo"` resource and `[method]utxo.<name>` functions.
fn encode_component(instances: &[Value], out_names: &mut Vec<String>) -> anyhow::Result<Vec<u8>> {
    let mut comp = ComponentBuilder::default();

    // Check if any method references an imported resource; if so, import an
    // abstract resource type at component type index 0 (`imported-resource`).
    let mut imported_res_idx: Option<u32> = None;
    if has_imported_resource(instances) {
        let ty_idx = comp.import(
            "imported-utxo",
            ComponentTypeRef::Type(TypeBounds::SubResource),
        );
        imported_res_idx = Some(ty_idx);
    }

    for (inst_pos, inst) in instances.iter().enumerate() {
        let inst =
            unwrap_variant(inst, "Instance").ok_or_else(|| anyhow!("expected Instance: {inst}"))?;
        let name = inst["name"]
            .as_str()
            .ok_or_else(|| anyhow!("expected instance name"))?
            .to_string();
        let methods = parse_list_entries(&inst["methods"])?;

        let mut inst_ty = InstanceType::new();
        // Type index 0 in the instance type is the exported `utxo` resource.
        inst_ty.export("utxo", ComponentTypeRef::Type(TypeBounds::SubResource));
        let mut next_ty_idx: u32 = 1;

        // If the component imported an external resource, alias it into this InstanceType.
        let local_imported_res = if let Some(outer_idx) = imported_res_idx {
            inst_ty.alias(wasm_encoder::Alias::Outer {
                count: 1,
                index: outer_idx,
                kind: wasm_encoder::ComponentOuterAliasKind::Type,
            });
            let idx = next_ty_idx;
            next_ty_idx += 1;
            Some(idx)
        } else {
            None
        };

        for method in methods {
            let m = unwrap_variant(method, "Method")
                .ok_or_else(|| anyhow!("expected Method: {method}"))?;
            let method_name = m["name"]
                .as_str()
                .ok_or_else(|| anyhow!("expected method name"))?;
            let is_async = match m["mode"].as_str() {
                Some("Sync") => false,
                Some("Async") => true,
                other => bail!("unexpected method mode: {other:?}"),
            };

            let recv_ty = encode_val_type(
                &m["receiver"],
                &mut inst_ty,
                &mut next_ty_idx,
                0,
                local_imported_res,
            )?;

            let mut params: Vec<(String, ComponentValType)> = vec![("self".to_string(), recv_ty)];
            for p in parse_list_entries(&m["parameters"])? {
                let p = unwrap_variant(p, "Parameter")
                    .ok_or_else(|| anyhow!("expected Parameter: {p}"))?;
                let pname = p["name"]
                    .as_str()
                    .ok_or_else(|| anyhow!("expected parameter name"))?
                    .to_string();
                let pty = encode_val_type(
                    &p["ty"],
                    &mut inst_ty,
                    &mut next_ty_idx,
                    0,
                    local_imported_res,
                )?;
                params.push((pname, pty));
            }

            let result = encode_optional_type(
                &m["result"],
                &mut inst_ty,
                &mut next_ty_idx,
                0,
                local_imported_res,
            )?;

            let mut func = inst_ty.ty().function();
            func.async_(is_async);
            func.params(params.iter().map(|(n, t)| (n.as_str(), *t)));
            func.result(result);
            let func_ty_idx = next_ty_idx;
            next_ty_idx += 1;

            inst_ty.export(
                format!("[method]utxo.{method_name}"),
                ComponentTypeRef::Func(func_ty_idx),
            );
        }

        let ty_idx = comp.type_instance(None, &inst_ty);
        let imported_inst_idx =
            comp.import(format!("in-{inst_pos}"), ComponentTypeRef::Instance(ty_idx));
        comp.export(
            &name,
            ComponentExportKind::Instance,
            imported_inst_idx,
            None,
        );
        out_names.push(name);
    }

    Ok(comp.finish())
}

fn has_imported_resource(val: &[Value]) -> bool {
    fn walk(v: &Value) -> bool {
        if unwrap_variant(v, "Imported").is_some() {
            return true;
        }
        match v {
            Value::Array(arr) => arr.iter().any(walk),
            Value::Object(map) => map.values().any(walk),
            _ => false,
        }
    }
    val.iter().any(walk)
}

fn encode_optional_type(
    v: &Value,
    inst_ty: &mut InstanceType,
    next_ty_idx: &mut u32,
    self_res_idx: u32,
    imported_res_idx: Option<u32>,
) -> anyhow::Result<Option<ComponentValType>> {
    if v.as_str() == Some("Absent") {
        Ok(None)
    } else if let Some(present) = unwrap_variant(v, "Present") {
        let ty = encode_val_type(
            &present["ty"],
            inst_ty,
            next_ty_idx,
            self_res_idx,
            imported_res_idx,
        )?;
        Ok(Some(ty))
    } else {
        bail!("unexpected OptionalType: {v}")
    }
}

fn encode_val_type(
    v: &Value,
    inst_ty: &mut InstanceType,
    next_ty_idx: &mut u32,
    self_res_idx: u32,
    imported_res_idx: Option<u32>,
) -> anyhow::Result<ComponentValType> {
    if v.as_str() == Some("Boolean") {
        return Ok(ComponentValType::Primitive(PrimitiveValType::Bool));
    }
    if let Some(s) = unwrap_variant(v, "Signed") {
        let prim = match parse_i128(&s["width"])? {
            8 => PrimitiveValType::S8,
            16 => PrimitiveValType::S16,
            32 => PrimitiveValType::S32,
            64 => PrimitiveValType::S64,
            w => bail!("unsupported signed width {w}"),
        };
        return Ok(ComponentValType::Primitive(prim));
    }
    if let Some(u) = unwrap_variant(v, "Unsigned") {
        let prim = match parse_i128(&u["width"])? {
            8 => PrimitiveValType::U8,
            16 => PrimitiveValType::U16,
            32 => PrimitiveValType::U32,
            64 => PrimitiveValType::U64,
            w => bail!("unsupported unsigned width {w}"),
        };
        return Ok(ComponentValType::Primitive(prim));
    }
    if let Some(o) = unwrap_variant(v, "Other") {
        let prim = match o["kind"].as_str() {
            Some("f32") => PrimitiveValType::F32,
            Some("f64") => PrimitiveValType::F64,
            Some("char") => PrimitiveValType::Char,
            Some("string") => PrimitiveValType::String,
            other => bail!("unsupported Other type kind: {other:?}"),
        };
        return Ok(ComponentValType::Primitive(prim));
    }
    if let Some(opt) = unwrap_variant(v, "Option") {
        let inner = encode_val_type(
            &opt["element"],
            inst_ty,
            next_ty_idx,
            self_res_idx,
            imported_res_idx,
        )?;
        inst_ty.ty().defined_type().option(inner);
        let idx = *next_ty_idx;
        *next_ty_idx += 1;
        return Ok(ComponentValType::Type(idx));
    }
    if let Some(res) = unwrap_variant(v, "Result") {
        let ok = encode_optional_type(
            &res["ok"],
            inst_ty,
            next_ty_idx,
            self_res_idx,
            imported_res_idx,
        )?;
        let err = encode_optional_type(
            &res["err"],
            inst_ty,
            next_ty_idx,
            self_res_idx,
            imported_res_idx,
        )?;
        inst_ty.ty().defined_type().result(ok, err);
        let idx = *next_ty_idx;
        *next_ty_idx += 1;
        return Ok(ComponentValType::Type(idx));
    }
    if let Some(tup) = unwrap_variant(v, "Tuple") {
        let members = parse_list_entries(&tup["members"])?;
        let encoded: Vec<ComponentValType> = members
            .iter()
            .map(|m| encode_val_type(m, inst_ty, next_ty_idx, self_res_idx, imported_res_idx))
            .collect::<anyhow::Result<_>>()?;
        inst_ty.ty().defined_type().tuple(encoded);
        let idx = *next_ty_idx;
        *next_ty_idx += 1;
        return Ok(ComponentValType::Type(idx));
    }
    if let Some(h) = unwrap_variant(v, "Handle") {
        let res_idx = if unwrap_variant(&h["resource"], "Instance").is_some() {
            self_res_idx
        } else if unwrap_variant(&h["resource"], "Imported").is_some() {
            imported_res_idx
                .context("imported resource handle used without imported resource type")?
        } else {
            bail!("unexpected ComponentResource: {}", h["resource"]);
        };
        match h["access"].as_str() {
            Some("Borrow") => inst_ty.ty().defined_type().borrow(res_idx),
            Some("Own") => inst_ty.ty().defined_type().own(res_idx),
            other => bail!("unexpected HandleAccess: {other:?}"),
        }
        let idx = *next_ty_idx;
        *next_ty_idx += 1;
        return Ok(ComponentValType::Type(idx));
    }
    bail!("unexpected ValueType: {v}")
}
