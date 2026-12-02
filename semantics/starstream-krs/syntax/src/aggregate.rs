//! Struct and enum declarations and record construction.

use crate::{
    AnnotationElements, ScopedName, SourceDeclaration, SourceExpr, SourceIdentifier, TypeAnnotation,
};

k::sorts! {
    Fields;
    Field: Fields;
    Variants;
    Variant: Variants;
    Initializers;
    Initializer: Initializers;
}

#[k::constructors(sort = SourceDeclaration, result = k::KResult)]
pub enum Aggregate {
    #[k::syntax("struct {name} {{ {fields} }}")]
    Struct {
        name: SourceIdentifier,
        fields: Fields,
    },
    #[k::syntax("struct {name} {{}}")]
    EmptyStruct { name: SourceIdentifier },
    #[k::syntax("enum {name} {{ {variants} }}")]
    Enum {
        name: SourceIdentifier,
        variants: Variants,
    },
    #[k::syntax("enum {name} {{}}")]
    EmptyEnum { name: SourceIdentifier },
}

#[k::constructors(sort = Field, result = k::KResult)]
pub enum FieldSyntax {
    #[k::syntax("{name}: {ty}")]
    Field {
        name: SourceIdentifier,
        ty: TypeAnnotation,
    },
}

#[k::constructors(sort = Fields, result = k::KResult)]
#[k::precedence((FieldTrailing) > right(FieldsMore))]
pub enum FieldList {
    #[k::syntax("{field}, {rest}")]
    FieldsMore { field: Field, rest: Fields },
    #[k::syntax("{field},")]
    FieldTrailing { field: Field },
}

#[k::constructors(sort = Variant, result = k::KResult)]
pub enum VariantSyntax {
    #[k::syntax("{name}")]
    UnitVariant { name: SourceIdentifier },
    #[k::syntax("{name}({types})")]
    TupleVariant {
        name: SourceIdentifier,
        types: AnnotationElements,
    },
    #[k::syntax("{name}()")]
    EmptyTupleVariant { name: SourceIdentifier },
    #[k::syntax("{name} {{ {fields} }}")]
    StructVariant {
        name: SourceIdentifier,
        fields: Fields,
    },
    #[k::syntax("{name} {{}}")]
    EmptyStructVariant { name: SourceIdentifier },
}

#[k::constructors(sort = Variants, result = k::KResult)]
#[k::precedence((VariantTrailing) > right(VariantsMore))]
pub enum VariantList {
    #[k::syntax("{variant}, {rest}")]
    VariantsMore { variant: Variant, rest: Variants },
    #[k::syntax("{variant},")]
    VariantTrailing { variant: Variant },
}

#[k::constructors(sort = SourceExpr, result = k::KResult)]
pub enum StructConstruction {
    #[k::syntax("{name} {{ {fields} }}")]
    StructLiteral {
        name: ScopedName,
        fields: Initializers,
    },
    #[k::syntax("{name} {{}}")]
    EmptyStructLiteral { name: ScopedName },
}

#[k::constructors(sort = Initializer, result = k::KResult)]
pub enum FieldInitializer {
    #[k::syntax("{name}: {value}")]
    Initializer {
        name: SourceIdentifier,
        value: SourceExpr,
    },
}

#[k::constructors(sort = Initializers, result = k::KResult)]
#[k::precedence((InitializerTrailing) > right(InitializersMore))]
pub enum InitializerList {
    #[k::syntax("{field}, {rest}")]
    InitializersMore {
        field: Initializer,
        rest: Initializers,
    },
    #[k::syntax("{field},")]
    InitializerTrailing { field: Initializer },
}
