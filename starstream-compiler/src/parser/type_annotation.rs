use chumsky::{prelude::*, recursive::recursive};
use starstream_types::ast::{Identifier, TypeAnnotation};

use super::{
    comment,
    context::{Extra, ParserInput},
    primitives,
};

pub fn parser<'a>() -> impl Parser<'a, ParserInput<'a>, TypeAnnotation, Extra<'a>> {
    recursive(|annotation| {
        let ws = comment::comments_and_whitespace();

        let named = primitives::scoped_name()
            .boxed()
            .then(
                just('<')
                    .padded()
                    .ignore_then(
                        annotation
                            .clone()
                            .separated_by(just(',').padded())
                            .allow_trailing()
                            .collect::<Vec<_>>(),
                    )
                    .then_ignore(just('>').padded())
                    .or_not(),
            )
            .map(|(name, generics)| TypeAnnotation::Named {
                name,
                generics: generics.unwrap_or_default(),
            });

        let unit = just('(')
            .then(ws)
            .then(just(')'))
            .map_with(|_, extra| TypeAnnotation::Named {
                name: vec![Identifier::new("()", extra.span())],
                generics: Vec::new(),
            });

        // Anonymous tuple type: `(A, B)`. At least two elements, so `()`
        // stays the unit type above and `(A)` is not valid syntax.
        let tuple = annotation
            .separated_by(just(',').padded())
            .at_least(2)
            .allow_trailing()
            .collect::<Vec<_>>()
            .delimited_by(just('(').padded(), just(')').padded())
            .map_with(|items, extra| TypeAnnotation::Tuple {
                items,
                span: extra.span(),
            });

        choice((tuple, unit, named)).padded()
    })
}
