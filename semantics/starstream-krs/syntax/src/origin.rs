//! Typed source annotations supplied by the parser's occurrence data.

use crate::{SourceExpr, SourceIdentifier};
use k::builtin::{Int, string};

#[k::constructors(sort = SourceExpr, result = k::KResult, internal)]
pub enum LocatedSourceExpression {
    /// The expression's half-open UTF-8 byte range within the source module.
    #[k::syntax("#locatedSourceExpression({expression}, {module}, {start}, {end})")]
    At {
        expression: SourceExpr,
        module: string::String,
        start: Int,
        end: Int,
    },
}

#[k::constructors(sort = SourceIdentifier, result = k::KResult, internal)]
pub enum LocatedSourceIdentifier {
    #[k::syntax("#locatedSourceIdentifier({name}, {module}, {start}, {end})")]
    At {
        name: SourceIdentifier,
        module: string::String,
        start: Int,
        end: Int,
    },
}
