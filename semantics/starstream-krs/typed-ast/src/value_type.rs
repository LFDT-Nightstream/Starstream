//! Language types in checked artifacts. Unresolved variables are scoped to their checked body.

use crate::aggregate::{EnumVariant, RecordField};
use crate::call::DeclarationId;
use k::builtin::{Int, List};
use starstream_syntax::PrimitiveType;

k::sorts! {
    ValueType;
    ValueTypes;
    EnumRepresentation;
    impl ValueType for PrimitiveType;
}

#[k::constructors(sort = ValueType, result = k::KResult, internal)]
pub enum AggregateType {
    #[k::syntax("#checkedTypeVariable({id})")]
    Variable { id: Int },
    #[k::syntax("unitType")]
    Unit(),
    #[k::syntax("tupleType({members})")]
    Tuple { members: ValueTypes },
    #[k::syntax("#recordShape({fields})")]
    Record { fields: List<RecordField> },
    #[k::syntax("#enumShape({representation}, {variants})")]
    Enum { representation: EnumRepresentation, variants: List<EnumVariant> },
    #[k::syntax("#resourceType({declaration})")]
    Resource { declaration: DeclarationId },
    #[k::syntax("#abiValueType({declaration})")]
    Abi { declaration: DeclarationId },
    #[k::syntax("#anyUtxoType")]
    AnyUtxo(),
    #[k::syntax("#anyTokenType")]
    AnyToken(),
    #[k::syntax("#concreteTokenType({declaration})")]
    ConcreteToken { declaration: DeclarationId },
}

/// The component representation carried by an otherwise structural sum.
#[k::constructors(sort = EnumRepresentation, result = k::KResult, internal)]
pub enum Representation {
    #[k::syntax("#variantRepresentation")]
    Variant(),
    #[k::syntax("#optionRepresentation")]
    Option(),
    #[k::syntax("#resultRepresentation")]
    Result(),
}

#[k::constructors(sort = ValueTypes, result = k::KResult, internal)]
pub enum Members {
    #[k::syntax("memberType({head}, {rest})")]
    More { head: ValueType, rest: ValueTypes },
    #[k::syntax("noMemberTypes")]
    End(),
}
