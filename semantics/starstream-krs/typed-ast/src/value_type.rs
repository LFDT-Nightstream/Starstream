//! Ground language types shared by static analysis and execution.

use starstream_syntax::PrimitiveType;

k::sorts! {
    ValueType;
    ValueTypes;
    impl ValueType for PrimitiveType;
}

#[k::constructors(sort = ValueType, result = k::KResult, internal)]
pub enum AggregateType {
    #[k::syntax("unitType")]
    Unit(),
    #[k::syntax("tupleType({members})")]
    Tuple { members: ValueTypes },
}

#[k::constructors(sort = ValueTypes, result = k::KResult, internal)]
pub enum Members {
    #[k::syntax("memberType({head}, {rest})")]
    More { head: ValueType, rest: ValueTypes },
    #[k::syntax("noMemberTypes")]
    End(),
}
