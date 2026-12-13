//! Checked token definitions and operations.

use crate::value_type::ValueType;
use crate::{CheckedResult, TypedBody, TypedParameter};
use k::builtin::{Bool, List, string};

k::sorts! { TokenOperation; TypedTokenField; TypedTokenMember; TokenMemberKind; }

#[k::constructors(sort = TokenOperation, result = k::KResult, internal)]
pub enum TokenAction {
    #[k::syntax("#tokenAttach")]
    Attach(),
    #[k::syntax("#tokenDetach")]
    Detach(),
}

#[k::constructors(sort = TypedTokenField, result = k::KResult, internal)]
pub enum Field {
    #[k::syntax("#checkedTokenField({name}, {ty}, {indexed})")]
    Field {
        name: string::String,
        ty: ValueType,
        indexed: Bool,
    },
}

#[k::constructors(sort = TokenMemberKind, result = k::KResult, internal)]
pub enum Kind {
    #[k::syntax("#tokenMintMember")]
    Mint(),
    #[k::syntax("#tokenBurnMember")]
    Burn(),
    #[k::syntax("#tokenAttachMember")]
    Attach(),
    #[k::syntax("#tokenDetachMember")]
    Detach(),
    #[k::syntax("#tokenHelperMember")]
    Helper(),
}

#[k::constructors(sort = TypedTokenMember, result = k::KResult, internal)]
pub enum Member {
    #[k::syntax("#checkedTokenMember({kind}, {name}, {parameters}, {result}, {body})")]
    Member {
        kind: TokenMemberKind,
        name: string::String,
        parameters: List<TypedParameter>,
        result: CheckedResult,
        body: TypedBody,
    },
}
