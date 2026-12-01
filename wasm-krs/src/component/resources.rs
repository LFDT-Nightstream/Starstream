//! WebAssembly Component Model resource syntax.
//!
//! Covers resource declarations (`(resource (rep i32) (dtor ...))`),
//! `(sub resource)` bounds, handle types (`(own ...)`, `(borrow ...)`), and
//! resource canonical intrinsics (`canon resource.new`, `canon resource.drop`,
//! `canon resource.rep`), heavily used by Starstream UTXO and token resources.

use crate::component::{CompDefinedType, CompTypeDef, ComponentField, TypeBound};
use crate::core::ValType;
use crate::lexical::{Index, WasmId};

/// Abstract resource type bound: `(sub resource)`.
#[k::constructors(sort = TypeBound, result = k::KResult)]
#[rustfmt::skip]
pub enum ResourceTypeBound {
    #[k::syntax("(sub resource)")]
    SubResource(),
}

/// Resource handle types (`(own <typeidx>)`, `(borrow <typeidx>)`).
#[k::constructors(sort = CompDefinedType, result = k::KResult)]
#[rustfmt::skip]
pub enum ResourceHandleType {
    #[k::syntax("(own {resource})")]
    Own { resource: Index },
    #[k::syntax("(borrow {resource})")]
    Borrow { resource: Index },
}

/// Concrete resource type definition inside `(type ...)`.
#[k::constructors(sort = CompTypeDef, result = k::KResult)]
#[rustfmt::skip]
pub enum ResourceTypeDef {
    #[k::syntax("(resource (rep {rep}))")]
    Resource { rep: ValType },
    #[k::syntax("(resource (rep {rep}) (dtor {dtor}))")]
    ResourceDtor { rep: ValType, dtor: Index },
}

/// Resource canonical intrinsics as component fields (`(core func (canon resource.* ...))`).
#[k::constructors(sort = ComponentField, result = k::KResult)]
#[rustfmt::skip]
pub enum ResourceCanonicalField {
    #[k::syntax("(core func (canon resource.new {resource}))")]
    ResourceNew { resource: Index },
    #[k::syntax("(core func {id} (canon resource.new {resource}))")]
    ResourceNewNamed { id: WasmId, resource: Index },

    #[k::syntax("(core func (canon resource.drop {resource}))")]
    ResourceDrop { resource: Index },
    #[k::syntax("(core func {id} (canon resource.drop {resource}))")]
    ResourceDropNamed { id: WasmId, resource: Index },

    #[k::syntax("(core func (canon resource.rep {resource}))")]
    ResourceRep { resource: Index },
    #[k::syntax("(core func {id} (canon resource.rep {resource}))")]
    ResourceRepNamed { id: WasmId, resource: Index },
}
