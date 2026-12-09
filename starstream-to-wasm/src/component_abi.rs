//! Component model canonical ABI implementation.
//!
//! Spec: <https://github.com/WebAssembly/component-model/blob/main/design/mvp/CanonicalABI.md>
#![allow(unused_variables)]
#![allow(dead_code)]

use std::rc::Rc;

use wasm_encoder::{InstructionSink, MemArg, MemArgTarget, ValType};

/// Function used to generate instructions to store a single value to memory.
pub type StoreFn = Box<dyn Fn(InstructionSink)>;

/// Component function signature type.
///
/// Non-static `resource` methods have a first parameter named `self` which is
/// a Borrow of that resource.
pub struct ComponentAbiFunctionSignature {
    pub params: Vec<(String, Rc<ComponentAbiType>)>,
    pub result: Option<Rc<ComponentAbiType>>,
}

/// Despecialized component value type. Like [`wasm_encoder::ComponentValType`].
#[derive(Hash, PartialEq, Eq, Debug)]
pub enum ComponentAbiType {
    Bool,
    S8,
    U8,
    S16,
    U16,
    S32,
    U32,
    S64,
    U64,
    F32,
    F64,
    Char,
    String,
    ErrorContext,
    List {
        ty: Rc<ComponentAbiType>,
        len: Option<u32>,
    },
    Record {
        name: String,
        fields: Vec<(String, Rc<ComponentAbiType>)>,
    },
    Tuple {
        fields: Vec<Rc<ComponentAbiType>>,
    },
    Variant {
        name: String,
        cases: Vec<(String, Option<Rc<ComponentAbiType>>)>,
    },
    Option {
        inner: Rc<ComponentAbiType>,
    },
    Result {
        ok: Option<Rc<ComponentAbiType>>,
        err: Option<Rc<ComponentAbiType>>,
    },
    Flags {
        labels: Vec<String>,
    },
    Own {
        resource: Rc<Resource>,
    },
    Borrow {
        resource: Rc<Resource>,
    },
    Stream,
    Future,
}

/// Resource type.
#[derive(Hash, PartialEq, Eq, Debug)]
pub struct Resource {
    /// The true name of the resource. How it will be exported. Like `utxo`.
    pub name: String,
    /// A globally unambiguous name, like `builtin-utxo` or `u-my-utxo`,
    /// for WIT `use` statements.
    pub full_name: String,
}

impl Resource {
    pub fn repr(&self) -> ValType {
        ValType::I32
    }
}

impl ComponentAbiType {
    pub fn convert_resource_to_owned(self: &Rc<Self>) -> Rc<ComponentAbiType> {
        match &**self {
            ComponentAbiType::Borrow { resource } => Rc::new(ComponentAbiType::Own {
                resource: resource.clone(),
            }),
            ComponentAbiType::List { ty, len } => Rc::new(ComponentAbiType::List {
                ty: ty.convert_resource_to_owned(),
                len: *len,
            }),
            ComponentAbiType::Record { name, fields } => Rc::new(ComponentAbiType::Record {
                name: name.clone(),
                fields: fields
                    .iter()
                    .map(|(name, ty)| (name.clone(), ty.convert_resource_to_owned()))
                    .collect(),
            }),
            ComponentAbiType::Tuple { fields } => Rc::new(ComponentAbiType::Tuple {
                fields: fields.iter().map(Self::convert_resource_to_owned).collect(),
            }),
            ComponentAbiType::Variant { name, cases } => Rc::new(ComponentAbiType::Variant {
                name: name.clone(),
                cases: cases
                    .iter()
                    .map(|(name, ty)| {
                        (
                            name.clone(),
                            ty.as_ref().map(Self::convert_resource_to_owned),
                        )
                    })
                    .collect(),
            }),
            ComponentAbiType::Option { inner } => Rc::new(ComponentAbiType::Option {
                inner: inner.convert_resource_to_owned(),
            }),
            ComponentAbiType::Result { ok, err } => Rc::new(ComponentAbiType::Result {
                ok: ok.as_ref().map(Self::convert_resource_to_owned),
                err: err.as_ref().map(Self::convert_resource_to_owned),
            }),
            _ => self.clone(),
        }
    }

    pub fn size_align(&self) -> (u32, u32) {
        (self.elem_size(), self.alignment())
    }

    // https://github.com/WebAssembly/component-model/blob/main/design/mvp/CanonicalABI.md#alignment
    pub fn alignment(&self) -> u32 {
        match self {
            ComponentAbiType::Bool => 1,
            ComponentAbiType::S8 | ComponentAbiType::U8 => 1,
            ComponentAbiType::S16 | ComponentAbiType::U16 => 2,
            ComponentAbiType::S32 | ComponentAbiType::U32 => 4,
            ComponentAbiType::S64 | ComponentAbiType::U64 => 8,
            ComponentAbiType::F32 => 4,
            ComponentAbiType::F64 => 8,
            ComponentAbiType::Char => 4,
            ComponentAbiType::String => 4,
            ComponentAbiType::ErrorContext => 4,
            ComponentAbiType::List { ty, len } => todo!(),
            ComponentAbiType::Record { name: _, fields } => {
                Self::alignment_record(fields.iter().map(|x| &*x.1))
            }
            ComponentAbiType::Tuple { fields } => {
                Self::alignment_record(fields.iter().map(|f| &**f))
            }
            ComponentAbiType::Variant { name: _, cases } => Self::alignment_variant(cases),
            ComponentAbiType::Option { inner } => Self::alignment_variant(&[
                ("none".to_string(), None),
                ("some".to_string(), Some(inner.clone())),
            ]),
            ComponentAbiType::Result { ok, err } => Self::alignment_variant(&[
                ("ok".to_string(), ok.clone()),
                ("error".to_string(), err.clone()),
            ]),
            ComponentAbiType::Flags { labels } => todo!(),
            ComponentAbiType::Own { resource } | ComponentAbiType::Borrow { resource } => 4,
            ComponentAbiType::Stream | ComponentAbiType::Future => 4,
        }
    }

    fn alignment_record<'a>(fields: impl Iterator<Item = &'a ComponentAbiType>) -> u32 {
        let mut a = 1;
        for f in fields {
            a = a.max(f.alignment());
        }
        a
    }

    fn alignment_variant(cases: &[(String, Option<Rc<ComponentAbiType>>)]) -> u32 {
        Self::discriminant_type(cases.len())
            .alignment()
            .max(Self::max_case_alignment(cases))
    }

    pub fn discriminant_type(n: usize) -> ComponentAbiType {
        if u8::try_from(n).is_ok() {
            ComponentAbiType::U8
        } else if u16::try_from(n).is_ok() {
            ComponentAbiType::U16
        } else if let Ok(m) = usize::try_from(u32::MAX)
            && n <= m
        {
            ComponentAbiType::U32
        } else {
            panic!("number of cases out of range for variant: {n}")
        }
    }

    fn max_case_alignment(cases: &[(String, Option<Rc<ComponentAbiType>>)]) -> u32 {
        let mut a = 1;
        for c in cases {
            if let Some(t) = &c.1 {
                a = a.max(t.alignment());
            }
        }
        a
    }

    // https://github.com/WebAssembly/component-model/blob/main/design/mvp/CanonicalABI.md#element-size
    pub fn elem_size(&self) -> u32 {
        match self {
            ComponentAbiType::Bool => 1,
            ComponentAbiType::S8 | ComponentAbiType::U8 => 1,
            ComponentAbiType::S16 | ComponentAbiType::U16 => 2,
            ComponentAbiType::S32 | ComponentAbiType::U32 => 4,
            ComponentAbiType::S64 | ComponentAbiType::U64 => 8,
            ComponentAbiType::F32 => 4,
            ComponentAbiType::F64 => 8,
            ComponentAbiType::Char => 4,
            ComponentAbiType::String => 8,
            ComponentAbiType::ErrorContext => 4,
            ComponentAbiType::List { ty, len } => todo!(),
            ComponentAbiType::Record { name: _, fields } => {
                Self::elem_size_record(fields.iter().map(|x| &*x.1))
            }
            ComponentAbiType::Tuple { fields } => {
                Self::elem_size_record(fields.iter().map(|f| &**f))
            }
            ComponentAbiType::Variant { name: _, cases } => Self::elem_size_variant(cases),
            ComponentAbiType::Option { inner } => Self::elem_size_variant(&[
                ("none".to_string(), None),
                ("some".to_string(), Some(inner.clone())),
            ]),
            ComponentAbiType::Result { ok, err } => Self::elem_size_variant(&[
                ("ok".to_string(), ok.clone()),
                ("error".to_string(), err.clone()),
            ]),
            ComponentAbiType::Flags { labels } => todo!(),
            ComponentAbiType::Own { .. } | ComponentAbiType::Borrow { .. } => 4,
            ComponentAbiType::Stream | ComponentAbiType::Future => 4,
        }
    }

    fn elem_size_record<'a>(fields: impl Iterator<Item = &'a ComponentAbiType> + Clone) -> u32 {
        let mut s = 0u32;
        for f in fields.clone() {
            s = s.next_multiple_of(f.alignment());
            s += f.elem_size();
        }
        assert!(s > 0);
        s.next_multiple_of(Self::alignment_record(fields))
    }

    fn elem_size_variant(cases: &[(String, Option<Rc<ComponentAbiType>>)]) -> u32 {
        let s = Self::discriminant_type(cases.len())
            .elem_size()
            .next_multiple_of(Self::max_case_alignment(cases));
        let mut cs = 0;
        for c in cases {
            if let Some(t) = &c.1 {
                cs = cs.max(t.elem_size());
            }
        }
        (s + cs).next_multiple_of(Self::alignment_variant(cases))
    }

    // https://github.com/WebAssembly/component-model/blob/main/design/mvp/CanonicalABI.md#storing
    pub fn get_store_fns(&self, memory_index: u32, offset: u64, out: &mut Vec<StoreFn>) {
        let mem_arg = MemArg {
            offset,
            align: log2(self.alignment()),
            target: MemArgTarget::Memory(memory_index),
            ordering: None,
        };
        match self {
            ComponentAbiType::Bool => {
                out.push(Box::new(move |mut i| {
                    i.i32_store8(mem_arg);
                }));
            }
            ComponentAbiType::S8 | ComponentAbiType::U8 => {
                out.push(Box::new(move |mut i| {
                    i.i32_store8(mem_arg);
                }));
            }
            ComponentAbiType::S16
            | ComponentAbiType::U16
            | ComponentAbiType::Own { .. }
            | ComponentAbiType::Borrow { .. } => {
                out.push(Box::new(move |mut i| {
                    i.i32_store16(mem_arg);
                }));
            }
            ComponentAbiType::S32 | ComponentAbiType::U32 => {
                out.push(Box::new(move |mut i| {
                    i.i32_store(mem_arg);
                }));
            }
            ComponentAbiType::S64 => {
                out.push(Box::new(move |mut i: InstructionSink<'_>| {
                    i.i64_store(mem_arg);
                }));
            }
            ComponentAbiType::U64 => {
                out.push(Box::new(move |mut i: InstructionSink<'_>| {
                    i.i64_store(mem_arg);
                }));
            }
            ComponentAbiType::F32 => todo!(),
            ComponentAbiType::F64 => todo!(),
            ComponentAbiType::Char => todo!(),
            ComponentAbiType::String => todo!(),
            ComponentAbiType::ErrorContext => todo!(),
            ComponentAbiType::List { .. } => todo!(),
            ComponentAbiType::Record { name: _, fields } => {
                let mut o = 0u64;
                for (_, f) in fields {
                    o = o.next_multiple_of(u64::from(f.alignment()));
                    f.get_store_fns(memory_index, offset + o, out);
                    o += u64::from(f.elem_size());
                }
            }
            ComponentAbiType::Tuple { fields } => {
                let mut o = 0u64;
                for f in fields {
                    o = o.next_multiple_of(u64::from(f.alignment()));
                    f.get_store_fns(memory_index, offset + o, out);
                    o += u64::from(f.elem_size());
                }
            }
            ComponentAbiType::Variant { .. } => todo!(),
            ComponentAbiType::Option { .. } => todo!(),
            ComponentAbiType::Result { .. } => todo!(),
            ComponentAbiType::Flags { .. } => todo!(),
            ComponentAbiType::Stream => todo!(),
            ComponentAbiType::Future => todo!(),
        }
    }
}

// https://github.com/WebAssembly/component-model/blob/main/design/mvp/CanonicalABI.md#flattening
pub const MAX_FLAT_PARAMS: usize = 16;
pub const MAX_FLAT_ASYNC_PARAMS: usize = 4;
pub const MAX_FLAT_RESULTS: usize = 1;

// Misc
fn log2(alignment: u32) -> u32 {
    match alignment {
        1 => 0,
        2 => 1,
        4 => 2,
        8 => 3,
        _ => panic!("alignment too big or not a power of 2: {alignment}"),
    }
}
