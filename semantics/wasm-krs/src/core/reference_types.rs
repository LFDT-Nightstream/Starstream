//! WebAssembly `reference-types` extension syntax.
//!
//! Adds `funcref`/`externref`, `ref.null`/`ref.is_null`/`ref.func`, table
//! instructions (`table.get`, `table.set`, `table.size`, `table.grow`,
//! `table.fill`), typed `select`, and explicit table-index `call_indirect`.

use crate::core::{HeapType, PlainInstr, RefType, Results, TypeUse};
use crate::lexical::Index;

/// Reference-types heap types (`func`, `extern`).
#[k::constructors(sort = HeapType, result = k::KResult)]
#[rustfmt::skip]
pub enum RefTypesHeapType {
    #[k::syntax("func")] Func(),
    #[k::syntax("extern")] Extern(),
}

/// Reference-types value types (`funcref`, `externref`).
#[k::constructors(sort = RefType, result = k::KResult)]
#[rustfmt::skip]
pub enum RefTypesRefType {
    #[k::syntax("funcref")] FuncRef(),
    #[k::syntax("externref")] ExternRef(),
}

/// Reference-types plain instructions.
#[k::constructors(sort = PlainInstr, result = k::KResult)]
#[rustfmt::skip]
pub enum ReferenceTypesInstr {
    #[k::syntax("ref.null {hty}")] RefNull { hty: HeapType },
    #[k::syntax("ref.is_null")] RefIsNull(),
    #[k::syntax("ref.func {func}")] RefFunc { func: Index },

    #[k::syntax("table.get")] TableGetDefault(),
    #[k::syntax("table.get {table}")] TableGet { table: Index },
    #[k::syntax("table.set")] TableSetDefault(),
    #[k::syntax("table.set {table}")] TableSet { table: Index },
    #[k::syntax("table.size")] TableSizeDefault(),
    #[k::syntax("table.size {table}")] TableSize { table: Index },
    #[k::syntax("table.grow")] TableGrowDefault(),
    #[k::syntax("table.grow {table}")] TableGrow { table: Index },
    #[k::syntax("table.fill")] TableFillDefault(),
    #[k::syntax("table.fill {table}")] TableFill { table: Index },

    /// Typed `select` with one or more explicit `(result ...)` clauses.
    #[k::syntax("select {results}")] TypedSelect { results: Results },

    /// `call_indirect` targeting an explicit table index.
    #[k::syntax("call_indirect {table}")]
    CallIndirectTableEmpty { table: Index },
    #[k::syntax("call_indirect {table} {ty}")]
    CallIndirectTable { table: Index, ty: TypeUse },
}
