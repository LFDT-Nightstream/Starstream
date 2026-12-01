//! WebAssembly `bulk-memory-operations` extension syntax.
//!
//! Adds bulk memory/table instructions (`memory.init`, `data.drop`,
//! `memory.copy`, `memory.fill`, `table.init`, `elem.drop`, `table.copy`) and
//! passive/declarative element and data segment forms.

use crate::core::{
    ElemItem, ElemItems, ElemList, Instrs, ModuleField, OffsetExpr, PlainInstr, RefType,
};
use crate::lexical::{Index, Indices, WasmId, WasmStrings};

/// Explicit element expression item: `(item <instr>*)`.
/// Folded instructions are also `ElemItem` via `FoldedInstr: ElemItem`.
#[k::constructors(sort = ElemItem, result = k::KResult)]
#[rustfmt::skip]
pub enum BulkElemItem {
    #[k::syntax("(item {expr})")]
    Item { expr: Instrs },
}

/// Typed element lists (`func <funcidx>*` or `<reftype> <elemexpr>*`).
#[k::constructors(sort = ElemList, result = k::KResult)]
#[rustfmt::skip]
pub enum BulkElemList {
    #[k::syntax("func")]
    FuncEmpty(),
    #[k::syntax("func {funcs}")]
    Func { funcs: Indices },
    #[k::syntax("{reftype}")]
    TypedEmpty { reftype: RefType },
    #[k::syntax("{reftype} {items}")]
    Typed { reftype: RefType, items: ElemItems },
}

/// Bulk memory and table instructions.
#[k::constructors(sort = PlainInstr, result = k::KResult)]
#[rustfmt::skip]
pub enum BulkMemoryInstr {
    #[k::syntax("memory.init {data}")] MemoryInit { data: Index },
    #[k::syntax("memory.init {mem} {data}")] MemoryInitMem { mem: Index, data: Index },
    #[k::syntax("data.drop {data}")] DataDrop { data: Index },
    #[k::syntax("memory.copy")] MemoryCopy(),
    #[k::syntax("memory.copy {dst} {src}")] MemoryCopyMem { dst: Index, src: Index },
    #[k::syntax("memory.fill")] MemoryFill(),
    #[k::syntax("memory.fill {mem}")] MemoryFillMem { mem: Index },

    #[k::syntax("table.init {elem}")] TableInit { elem: Index },
    #[k::syntax("table.init {table} {elem}")] TableInitTable { table: Index, elem: Index },
    #[k::syntax("elem.drop {elem}")] ElemDrop { elem: Index },
    #[k::syntax("table.copy")] TableCopy(),
    #[k::syntax("table.copy {dst} {src}")] TableCopyTable { dst: Index, src: Index },
}

/// Passive and declarative element/data module fields introduced by bulk-memory.
#[k::constructors(sort = ModuleField, result = k::KResult)]
#[rustfmt::skip]
pub enum BulkMemoryModuleField {
    // -- Passive data segments --
    #[k::syntax("(data)")]
    DataPassiveEmpty(),
    #[k::syntax("(data {bytes})")]
    DataPassive { bytes: WasmStrings },
    #[k::syntax("(data {id})")]
    DataPassiveNamedEmpty { id: WasmId },
    #[k::syntax("(data {id} {bytes})")]
    DataPassiveNamed { id: WasmId, bytes: WasmStrings },

    // -- Passive element segments --
    #[k::syntax("(elem {list})")]
    ElemPassive { list: ElemList },
    #[k::syntax("(elem {id} {list})")]
    ElemPassiveNamed { id: WasmId, list: ElemList },

    // -- Declarative element segments --
    #[k::syntax("(elem declare {list})")]
    ElemDeclarative { list: ElemList },
    #[k::syntax("(elem {id} declare {list})")]
    ElemDeclarativeNamed { id: WasmId, list: ElemList },

    // -- Active element segments with typed element lists --
    #[k::syntax("(elem {offset} {list})")]
    ElemActiveList { offset: OffsetExpr, list: ElemList },
    #[k::syntax("(elem {id} {offset} {list})")]
    ElemActiveListNamed {
        id: WasmId,
        offset: OffsetExpr,
        list: ElemList,
    },
    #[k::syntax("(elem (table {table}) {offset} {list})")]
    ElemActiveTableList {
        table: Index,
        offset: OffsetExpr,
        list: ElemList,
    },
    #[k::syntax("(elem {id} (table {table}) {offset} {list})")]
    ElemActiveTableListNamed {
        id: WasmId,
        table: Index,
        offset: OffsetExpr,
        list: ElemList,
    },
}
