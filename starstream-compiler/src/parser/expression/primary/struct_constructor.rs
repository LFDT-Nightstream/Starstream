use chumsky::prelude::*;
use starstream_types::ast::{Expr, Spanned, StructFieldInitializer};

use crate::parser::{
    ParserExt, comment,
    context::{Extra, ParserInput},
    expression::primary::scoped_name,
    primitives,
};

pub fn struct_constructor<'a>(
    expression: impl Parser<'a, ParserInput<'a>, Spanned<Expr>, Extra<'a>> + Clone + 'a,
) -> impl Parser<'a, ParserInput<'a>, Spanned<Expr>, Extra<'a>> {
    let ws = comment::comments_and_whitespace();
    let sep = ws.clone().then(just(',')).then(ws.clone());

    scoped_name()
        .then(
            ws.clone()
                .then(
                    field_initializer(expression)
                        .separated_by(sep)
                        .allow_trailing()
                        .collect::<Vec<_>>(),
                )
                .then(ws)
                .map(|((_, fields), _)| fields)
                .delimited_by(just('{').padded(), just('}').padded()),
        )
        .map(|(name, fields)| Expr::StructConstructor { name, fields })
        .spanned()
}

pub fn field_initializer<'a>(
    expression: impl Parser<'a, ParserInput<'a>, Spanned<Expr>, Extra<'a>> + Clone + 'a,
) -> impl Parser<'a, ParserInput<'a>, StructFieldInitializer, Extra<'a>> {
    let ws = comment::comments_and_whitespace();

    primitives::identifier()
        .then(ws.clone())
        .then_ignore(just(':'))
        .then(ws)
        .then(expression)
        .map(|(((name, _), _), value)| StructFieldInitializer { name, value })
}

#[cfg(test)]
mod tests {
    #[test]
    fn struct_literal_expression() {
        assert_expression_snapshot!(
            r#"
            Point {
                x: 10,
                y: value + 1,
            }
            "#
        );
    }
}
