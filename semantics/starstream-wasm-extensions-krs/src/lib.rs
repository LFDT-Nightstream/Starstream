//! Starstream-specific WebAssembly & Component Model extensions on top of
//! [`wasm_krs`].
//!
//! Extends `wasm_krs::component::CompExternName` with Component Model
//! extern-name qualifiers used by `starstream-to-wasm` and `starstream-runtime`:
//! - `(implements "...")` (`wasm_component_model_implements(true)`)
//! - `(version-suffix "...")` (concrete syntax; gated on `cm-canon-names` in Wasmtime 51)
//! - `(external-id "...")` (`wasm_component_model_implements(true)`)
//!
//! Qualifiers are accepted at most once each in canonical WAT printer order:
//! `"name" (implements "...")? (version-suffix "...")? (external-id "...")?`.
//!
//! Operational semantics (matching Wasmtime 51 with `--component-model-implements`):
//! - Runtime export/import resolution keys on the primary `"name"` via
//!   [`DecodeCompExternName`]; neither `(implements "...")` nor `(external-id "...")`
//!   aliases the item under a secondary runtime key.
//! - `(implements "...")` is validated on component exports, component imports,
//!   inline instance exports, and instance/component type declarations:
//!   1. Only `instance` items may carry `(implements "...")`.
//!   2. The primary extern name must be a plain kebab-name (not an interface name).
//!   3. The `(implements "...")` target must be a valid interface name (`ns:pkg/iface[@ver]`).
//! - `(external-id "...")` is permitted on any item kind with any string payload.
//!
//! Composed with `wasm-krs` via `[package.metadata.krs.definitions.main]`:
//! `dependencies = ["wasm-krs:main"]`.

use k::Term;
use k::builtin::{Bool, Int, string};
use wasm_krs::component::structure::{
    CompInstanceExportSyntax, CompItemRefSyntax, ComponentFieldSyntax,
};
use wasm_krs::component::types::{
    CompExternDescSyntax, CompTypeDefSyntax, ComponentTypeDeclSyntax, InstanceTypeDeclSyntax,
};
use wasm_krs::component::{
    CompExternDesc, CompExternName, CompInstanceExports, CompInstanceExportsSeq, CompItemRef,
    CompTypeDef, ComponentField, ComponentFields, ComponentFieldsSeq, ComponentTypeDecls,
    ComponentTypeDeclsSeq, InstanceTypeDecls, InstanceTypeDeclsSeq,
};
use wasm_krs::lexical::WasmString;
use wasm_krs::semantics::component::{ComponentControl, DecodeCompExternName};
use wasm_krs::semantics::tokens::DecodeWasmString;
use wasm_krs::semantics::{ExecControlCtor, ExecStatusCtor, WasmMachine};

k::sorts! {
    // Non-empty canonical sequence of qualifiers on a `CompExternName`:
    // `(implements "...")? (version-suffix "...")? (external-id "...")?`.
    CompExternNameAttrs;
    // Qualifiers allowed after `(implements "...")`: `(version-suffix "...")? (external-id "...")?`.
    CompExternNameAfterImplements: CompExternNameAttrs;
    // Qualifiers allowed after `(version-suffix "...")`: `(external-id "...")`.
    CompExternNameAfterVersionSuffix: CompExternNameAfterImplements;
}

/// `(implements "...")` qualifier, optionally followed by `version-suffix` / `external-id`.
#[k::constructors(sort = CompExternNameAttrs, result = k::KResult)]
#[rustfmt::skip]
pub enum CompExternNameImplementsSyntax {
    /// Standalone `(implements "...")` qualifier.
    #[k::syntax("(implements {iface})")]
    ImplementsOnly { iface: WasmString },
    /// `(implements "...")` followed by `(version-suffix ...)` and/or `(external-id ...)`.
    #[k::syntax("(implements {iface}) {rest}")]
    ImplementsThen {
        iface: WasmString,
        rest: CompExternNameAfterImplements,
    },
}

/// `(version-suffix "...")` qualifier, optionally followed by `(external-id "...")`.
#[k::constructors(sort = CompExternNameAfterImplements, result = k::KResult)]
#[rustfmt::skip]
pub enum CompExternNameVersionSuffixSyntax {
    /// Standalone `(version-suffix "...")` qualifier.
    #[k::syntax("(version-suffix {suffix})")]
    VersionSuffixOnly { suffix: WasmString },
    /// `(version-suffix "...")` followed by `(external-id "...")`.
    #[k::syntax("(version-suffix {suffix}) {rest}")]
    VersionSuffixThen {
        suffix: WasmString,
        rest: CompExternNameAfterVersionSuffix,
    },
}

/// `(external-id "...")` qualifier (always last in canonical order).
#[k::constructors(sort = CompExternNameAfterVersionSuffix, result = k::KResult)]
#[rustfmt::skip]
pub enum CompExternNameExternalIdSyntax {
    /// Starstream / Component Model `external-id` qualifier (`(external-id "...")`).
    #[k::syntax("(external-id {id})")]
    ExternalId { id: WasmString },
}

/// Component extern name with one or more qualifiers in canonical order (bare
/// `"name"` is a `CompExternName` in `wasm_krs` via `impl CompExternName for WasmString`).
#[k::constructors(sort = CompExternName, result = k::KResult)]
#[rustfmt::skip]
pub enum CompExternNameSyntax {
    #[k::syntax("{name} {attrs}")]
    ExternName {
        name: WasmString,
        attrs: CompExternNameAttrs,
    },
}

k::equations! {
    for DecodeCompExternName;
    dcen_attr: CompExternNameSyntax::ExternName(s, _) => DecodeWasmString(s);
}

// ---------------------------------------------------------------------------
// Component Model `implements` Validation Semantics (Wasmtime 51)
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn FirstErr(a: Term<string::String>, b: Term<string::String>) -> Term<string::String> {
    if a != "" { a } else { b }
}

/// A name starts with a letter. Each hyphen-delimited word uses one ASCII case.
/// Digits do not establish case and may start a subsequent word.
#[k::function(total, internal)]
pub fn IsValidKebabName(s: Term<string::String>) -> Term<Bool> {
    IsValidKebabSlice(s, 0, string::length(s))
}

#[k::function(
    total,
    internal,
    assumed = "called only with 0 <= start <= end <= string::length(s); 1-char substr always has length 1"
)]
pub fn IsValidKebabSlice(s: Term<string::String>, start: Term<Int>, end: Term<Int>) -> Term<Bool> {
    if end <= start {
        false
    } else {
        IsValidKebabStart(
            s,
            start + 1,
            end,
            string::ord(string::substr(s, start, start + 1)),
            string::ord(string::substr(s, end - 1, end)),
        )
    }
}

#[k::function(total, internal)]
pub fn IsValidKebabStart(
    s: Term<string::String>,
    next: Term<Int>,
    end: Term<Int>,
    first: Term<Int>,
    last: Term<Int>,
) -> Term<Bool> {
    if ((first >= 97 && first <= 122) || (first >= 65 && first <= 90)) && last != 45 {
        IsValidKebabRest(s, next, end, false, first)
    } else {
        false
    }
}

#[k::function(
    total,
    internal,
    assumed = "called only with 0 <= idx <= end <= string::length(s); 1-char substr has length 1"
)]
pub fn IsValidKebabRest(
    s: Term<string::String>,
    idx: Term<Int>,
    end: Term<Int>,
    prev_dash: Term<Bool>,
    letter: Term<Int>,
) -> Term<Bool> {
    if idx >= end {
        true
    } else {
        IsValidKebabStep(
            s,
            idx,
            end,
            prev_dash,
            letter,
            string::ord(string::substr(s, idx, idx + 1)),
        )
    }
}

#[k::function(total, internal)]
pub fn IsValidKebabStep(
    s: Term<string::String>,
    idx: Term<Int>,
    end: Term<Int>,
    prev_dash: Term<Bool>,
    letter: Term<Int>,
    ch: Term<Int>,
) -> Term<Bool> {
    if ch == 45 {
        if prev_dash {
            false
        } else {
            IsValidKebabRest(s, idx + 1, end, true, 0)
        }
    } else if ch >= 48 && ch <= 57 {
        IsValidKebabRest(s, idx + 1, end, false, letter)
    } else if ch >= 97 && ch <= 122 && !(letter >= 65 && letter <= 90) {
        IsValidKebabRest(s, idx + 1, end, false, ch)
    } else if ch >= 65 && ch <= 90 && !(letter >= 97 && letter <= 122) {
        IsValidKebabRest(s, idx + 1, end, false, ch)
    } else {
        false
    }
}

/// Returns `true` iff `s` is a valid Component Model interface name of the form
/// `namespace:package/interface` or `namespace:package/interface@version`.
#[k::function(total, internal)]
pub fn IsValidInterfaceName(s: Term<string::String>) -> Term<Bool> {
    IsValidInterfaceAt(
        s,
        string::find(s, ":", 0),
        string::find(s, "/", 0),
        string::length(s),
    )
}

#[k::function(total, internal)]
pub fn IsValidInterfaceAt(
    s: Term<string::String>,
    colon: Term<Int>,
    slash: Term<Int>,
    len: Term<Int>,
) -> Term<Bool> {
    if colon <= 0 || slash <= colon + 1 {
        false
    } else {
        IsValidKebabSlice(s, 0, colon)
            && IsValidKebabSlice(s, colon + 1, slash)
            && IsValidInterfaceTailAt(s, slash + 1, len, string::find(s, "@", 0))
    }
}

#[k::function(total, internal)]
pub fn IsValidInterfaceTailAt(
    s: Term<string::String>,
    start: Term<Int>,
    len: Term<Int>,
    at: Term<Int>,
) -> Term<Bool> {
    if at < 0 {
        IsValidKebabSlice(s, start, len)
    } else {
        IsValidKebabSlice(s, start, at) && VersionPart(s, at + 1, len, 0, 0, true, false, 0)
    }
}

/// Parts 0..2 are the numeric core, 3 is prerelease, 4 is build metadata.
/// Leading zeroes are forbidden in numeric core and numeric prerelease identifiers.
#[k::function(
    total,
    internal,
    assumed = "index is within the decoded name or at its end"
)]
pub fn VersionPart(
    s: Term<string::String>,
    index: Term<Int>,
    len: Term<Int>,
    part: Term<Int>,
    size: Term<Int>,
    numeric: Term<Bool>,
    zero: Term<Bool>,
    value: Term<Int>,
) -> Term<Bool> {
    if index >= len {
        part >= 2 && size > 0 && !(part < 4 && numeric && zero && size > 1)
    } else {
        VersionChar(
            s,
            index,
            len,
            part,
            size,
            numeric,
            zero,
            value,
            string::ord(string::substr(s, index, index + 1)),
        )
    }
}

#[k::function(total, internal)]
pub fn VersionDigitValue(part: Term<Int>, value: Term<Int>, ch: Term<Int>) -> Term<Int> {
    if part < 3 { value * 10 + ch - 48 } else { 0 }
}

#[k::function(total, internal)]
pub fn VersionChar(
    s: Term<string::String>,
    index: Term<Int>,
    len: Term<Int>,
    part: Term<Int>,
    size: Term<Int>,
    numeric: Term<Bool>,
    zero: Term<Bool>,
    value: Term<Int>,
    ch: Term<Int>,
) -> Term<Bool> {
    // The pinned component validator represents each numeric core field
    // as a u64. Prerelease and build identifiers are strings.
    if part < 3 && ch >= 48 && ch <= 57 && value * 10 + ch - 48 > 18446744073709551615 {
        false
    } else if ch >= 48 && ch <= 57 {
        VersionPart(
            s,
            index + 1,
            len,
            part,
            size + 1,
            numeric,
            zero || (size == 0 && ch == 48),
            VersionDigitValue(part, value, ch),
        )
    } else if part >= 3 && (ch == 45 || (ch >= 65 && ch <= 90) || (ch >= 97 && ch <= 122)) {
        VersionPart(s, index + 1, len, part, size + 1, false, false, 0)
    } else if size == 0 || (part < 4 && numeric && zero && size > 1) {
        false
    } else if ch == 46 && part < 2 {
        VersionPart(s, index + 1, len, part + 1, 0, true, false, 0)
    } else if ch == 46 && part >= 3 {
        VersionPart(s, index + 1, len, part, 0, true, false, 0)
    } else if ch == 45 && part == 2 {
        VersionPart(s, index + 1, len, 3, 0, true, false, 0)
    } else if ch == 43 && (part == 2 || part == 3) {
        VersionPart(s, index + 1, len, 4, 0, true, false, 0)
    } else {
        false
    }
}

/// Validates a `(implements "...")` qualifier against item kind, primary extern
/// name, and interface target name. Returns `""` if valid.
#[k::function(total, internal)]
pub fn CheckImplementsParts(
    primary: Term<string::String>,
    iface: Term<string::String>,
    is_inst: Term<Bool>,
) -> Term<string::String> {
    if !is_inst {
        "only instances can have an `implements`"
    } else if !IsValidKebabName(primary) {
        "extern name is not valid with `implements`"
    } else if !IsValidInterfaceName(iface) {
        "implements target must be a valid interface name"
    } else {
        ""
    }
}

/// Inspects qualifier list `attrs` and validates `(implements "...")` when present.
#[k::function(total, internal)]
pub fn CheckImplementsAttrs(
    attrs: Term<CompExternNameAttrs>,
    primary: Term<WasmString>,
    is_inst: Term<Bool>,
) -> Term<string::String>;

k::equations! {
    for CheckImplementsAttrs;
    cia_impl_only: (CompExternNameImplementsSyntax::ImplementsOnly(iface), primary, is_inst) =>
        CheckImplementsParts(DecodeWasmString(primary), DecodeWasmString(iface), is_inst);
    cia_impl_then: (CompExternNameImplementsSyntax::ImplementsThen(iface, _), primary, is_inst) =>
        CheckImplementsParts(DecodeWasmString(primary), DecodeWasmString(iface), is_inst);
    cia_vs_only: (CompExternNameVersionSuffixSyntax::VersionSuffixOnly(_), _, _) => "";
    cia_vs_then: (CompExternNameVersionSuffixSyntax::VersionSuffixThen(_, _), _, _) => "";
    cia_eid: (CompExternNameExternalIdSyntax::ExternalId(_), _, _) => "";
}

/// Validates any `(implements "...")` qualifier present on `name`.
#[k::function(total, internal)]
pub fn CheckImplementsExternName(
    name: Term<CompExternName>,
    is_inst: Term<Bool>,
) -> Term<string::String>;

k::equations! {
    for CheckImplementsExternName;
    cien_attr: (CompExternNameSyntax::ExternName(primary, attrs), is_inst) =>
        CheckImplementsAttrs(attrs, primary, is_inst);
    #[k::equation(owise)]
    cien_bare: (_, _) => "";
}

#[k::function(total, internal)]
pub fn IsInstanceItemRef(item: Term<CompItemRef>) -> Term<Bool>;

k::equations! {
    for IsInstanceItemRef;
    iiir_inst: CompItemRefSyntax::Instance(_) => true;
    #[k::equation(owise)]
    iiir_other: _ => false;
}

#[k::function(total, internal)]
pub fn IsInstanceExternDesc(desc: Term<CompExternDesc>) -> Term<Bool>;

k::equations! {
    for IsInstanceExternDesc;
    iied_t: CompExternDescSyntax::InstanceType(_) => true;
    iied_tn: CompExternDescSyntax::InstanceTypeNamed(_, _) => true;
    iied_ie: CompExternDescSyntax::InstanceInlineEmpty() => true;
    iied_ine: CompExternDescSyntax::InstanceInlineNamedEmpty(_) => true;
    iied_i: CompExternDescSyntax::InstanceInline(_) => true;
    iied_in: CompExternDescSyntax::InstanceInlineNamed(_, _) => true;
    #[k::equation(owise)]
    iied_other: _ => false;
}

#[k::function(total, internal)]
pub fn CheckInlineExportsImplements(exps: Term<CompInstanceExports>) -> Term<string::String>;

k::equations! {
    for CheckInlineExportsImplements;
    ciei_cons: CompInstanceExportsSeq::Cons(h, t) =>
        FirstErr(
            CheckInlineExportsImplements(h),
            CheckInlineExportsImplements(t),
        );
    ciei_exp: CompInstanceExportSyntax::Export(name, item) =>
        CheckImplementsExternName(name, IsInstanceItemRef(item));
}

#[k::function(total, internal)]
pub fn CheckExternDescImplements(desc: Term<CompExternDesc>) -> Term<string::String>;

k::equations! {
    for CheckExternDescImplements;
    cedi_ii: CompExternDescSyntax::InstanceInline(decls) =>
        CheckInstanceTypeDeclsImplements(decls);
    cedi_iin: CompExternDescSyntax::InstanceInlineNamed(_, decls) =>
        CheckInstanceTypeDeclsImplements(decls);
    cedi_ci: CompExternDescSyntax::ComponentInline(decls) =>
        CheckComponentTypeDeclsImplements(decls);
    cedi_cin: CompExternDescSyntax::ComponentInlineNamed(_, decls) =>
        CheckComponentTypeDeclsImplements(decls);
    #[k::equation(owise)]
    cedi_other: _ => "";
}

#[k::function(total, internal)]
pub fn CheckInstanceTypeDeclsImplements(decls: Term<InstanceTypeDecls>) -> Term<string::String>;

k::equations! {
    for CheckInstanceTypeDeclsImplements;
    citds_cons: InstanceTypeDeclsSeq::Cons(h, t) =>
        FirstErr(
            CheckInstanceTypeDeclsImplements(h),
            CheckInstanceTypeDeclsImplements(t),
        );
    citd_exp: InstanceTypeDeclSyntax::Export(name, desc) =>
        FirstErr(
            CheckImplementsExternName(name, IsInstanceExternDesc(desc)),
            CheckExternDescImplements(desc),
        );
    citd_exp_n: InstanceTypeDeclSyntax::ExportNamed(_, name, desc) =>
        FirstErr(
            CheckImplementsExternName(name, IsInstanceExternDesc(desc)),
            CheckExternDescImplements(desc),
        );
    citd_ty: InstanceTypeDeclSyntax::Type(ty) => CheckCompTypeImplements(ty);
    citd_ty_n: InstanceTypeDeclSyntax::TypeNamed(_, ty) => CheckCompTypeImplements(ty);
    #[k::equation(owise)]
    citd_other: _ => "";
}

#[k::function(total, internal)]
pub fn CheckComponentTypeDeclsImplements(decls: Term<ComponentTypeDecls>) -> Term<string::String>;

k::equations! {
    for CheckComponentTypeDeclsImplements;
    cctds_cons: ComponentTypeDeclsSeq::Cons(h, t) =>
        FirstErr(
            CheckComponentTypeDeclsImplements(h),
            CheckComponentTypeDeclsImplements(t),
        );
    cctd_imp: ComponentTypeDeclSyntax::Import(name, desc) =>
        FirstErr(
            CheckImplementsExternName(name, IsInstanceExternDesc(desc)),
            CheckExternDescImplements(desc),
        );
    cctd_imp_n: ComponentTypeDeclSyntax::ImportNamed(_, name, desc) =>
        FirstErr(
            CheckImplementsExternName(name, IsInstanceExternDesc(desc)),
            CheckExternDescImplements(desc),
        );
    cctd_exp: ComponentTypeDeclSyntax::Export(name, desc) =>
        FirstErr(
            CheckImplementsExternName(name, IsInstanceExternDesc(desc)),
            CheckExternDescImplements(desc),
        );
    cctd_exp_n: ComponentTypeDeclSyntax::ExportNamed(_, name, desc) =>
        FirstErr(
            CheckImplementsExternName(name, IsInstanceExternDesc(desc)),
            CheckExternDescImplements(desc),
        );
    cctd_ty: ComponentTypeDeclSyntax::Type(ty) => CheckCompTypeImplements(ty);
    cctd_ty_n: ComponentTypeDeclSyntax::TypeNamed(_, ty) => CheckCompTypeImplements(ty);
    #[k::equation(owise)]
    cctd_other: _ => "";
}

#[k::function(total, internal)]
pub fn CheckCompTypeImplements(ty: Term<CompTypeDef>) -> Term<string::String>;

k::equations! {
    for CheckCompTypeImplements;
    ccti_inst: CompTypeDefSyntax::Instance(decls) => CheckInstanceTypeDeclsImplements(decls);
    ccti_comp: CompTypeDefSyntax::Component(decls) => CheckComponentTypeDeclsImplements(decls);
    #[k::equation(owise)]
    ccti_other: _ => "";
}

/// Nested declarations require validation even when no instance is created.
#[k::function(total, internal)]
pub fn NestedImplementsErr(fields: Term<ComponentFields>) -> Term<string::String>;

k::equations! {
    for NestedImplementsErr;
    nested_cons: ComponentFieldsSeq::Cons(h, t) => FirstErr(FieldImplementsErr(h), NestedImplementsErr(t));
    #[k::equation(owise)]
    nested_other: _ => "";
}

#[k::equation]
fn nested_one(
    f: Term<ComponentField>,
    k::term![NestedImplementsErr(f)]: Term<string::String>,
) -> Term<string::String> {
    FieldImplementsErr(f)
}

/// Validates any `(implements "...")` qualifiers appearing on a `ComponentField`
/// before `wasm_krs` executes it. Returns `""` when valid.
#[k::function(total, internal)]
pub fn FieldImplementsErr(field: Term<ComponentField>) -> Term<string::String>;

k::equations! {
    for FieldImplementsErr;
    fie_nested: ComponentFieldSyntax::NestedComponent(fields) => NestedImplementsErr(fields);
    fie_named_nested: ComponentFieldSyntax::NestedComponentNamed(_, fields) => NestedImplementsErr(fields);
    fie_export_nested: ComponentFieldSyntax::NestedComponentExport(_, fields) => NestedImplementsErr(fields);
    fie_named_export_nested: ComponentFieldSyntax::NestedComponentNamedExport(_, _, fields) => NestedImplementsErr(fields);
    fie_export: ComponentFieldSyntax::Export(name, item) =>
        CheckImplementsExternName(name, IsInstanceItemRef(item));
    fie_export_named: ComponentFieldSyntax::ExportNamed(_, name, item) =>
        CheckImplementsExternName(name, IsInstanceItemRef(item));
    fie_export_ascribed: ComponentFieldSyntax::ExportAscribed(name, item, desc) =>
        FirstErr(
            CheckImplementsExternName(name, IsInstanceItemRef(item)),
            CheckExternDescImplements(desc),
        );
    fie_export_ascribed_named: ComponentFieldSyntax::ExportAscribedNamed(_, name, item, desc) =>
        FirstErr(
            CheckImplementsExternName(name, IsInstanceItemRef(item)),
            CheckExternDescImplements(desc),
        );
    fie_import: ComponentFieldSyntax::Import(name, desc) =>
        FirstErr(
            CheckImplementsExternName(name, IsInstanceExternDesc(desc)),
            CheckExternDescImplements(desc),
        );
    fie_inline_inst: ComponentFieldSyntax::InstanceFromExports(exps) =>
        CheckInlineExportsImplements(exps);
    fie_inline_inst_named: ComponentFieldSyntax::InstanceFromExportsNamed(_, exps) =>
        CheckInlineExportsImplements(exps);
    fie_type: ComponentFieldSyntax::Type(ty) => CheckCompTypeImplements(ty);
    fie_type_named: ComponentFieldSyntax::TypeNamed(_, ty) => CheckCompTypeImplements(ty);
    #[k::equation(owise)]
    fie_other: _ => "";
}

k::rules! {
    for WasmMachine;

    /// Reject invalid `(implements "...")` qualifiers (non-instance item, invalid
    /// primary name, or non-interface target) before `wasm_krs` processes the field.
    #[k::rule(priority = 20)]
    #[k::requires(FieldImplementsErr(field) != "")]
    comp_field_implements_invalid: {
        k: [ComponentControl::InstCompField(_, field, _, _, _), ..],
        status: ExecStatusCtor::Running(),
    } => {
        k: [ExecControlCtor::Trap(FieldImplementsErr(field)), ..],
        status: ExecStatusCtor::Running(),
    };
}

#[cfg(test)]
mod tests {
    #[test]
    fn host_descriptors_register_without_error() {
        let count = k::host_descriptors().count();
        assert!(
            count > 0,
            "expected registered KRS descriptors from starstream-wasm-extensions-krs + wasm-krs"
        );
    }
}
