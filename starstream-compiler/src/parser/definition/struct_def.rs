use chumsky::prelude::*;
use starstream_types::ast::{StructDef, StructField};

use crate::parser::{
    comment,
    context::{Extra, ParserInput},
    primitives, type_annotation,
};

pub fn parser<'a>() -> impl Parser<'a, ParserInput<'a>, StructDef, Extra<'a>> {
    let type_parser = type_annotation::parser().boxed();

    let comments_padding = comment::comments_and_whitespace();

    // Parse field body: name: type (boxed to allow cloning)
    let field_body = primitives::identifier()
        .then(comments_padding.clone())
        .then_ignore(just(':'))
        .then(comments_padding.clone())
        .then(type_parser)
        .map_with(|(((name, _), _), ty), extra| StructField {
            name,
            ty,
            span: extra.span(),
        })
        .boxed();

    // Field with mandatory comma (handles inline comments before and after comma)
    let field_with_comma = comments_padding
        .clone()
        .then(field_body.clone())
        .then(comments_padding.clone())
        .then(just(',').padded().then(comments_padding.clone()))
        .map(|(((_, field), _), _)| field);

    // Last field without trailing comma
    let last_field = comments_padding
        .clone()
        .then(field_body)
        .then(comments_padding.clone())
        .map(|((_, field), _)| field);

    // Fields: zero or more with commas, optionally one without, plus any trailing comments
    let fields = field_with_comma
        .repeated()
        .collect::<Vec<_>>()
        .then(last_field.or_not())
        .then(comments_padding)
        .map(|((mut fields, last), _)| {
            fields.extend(last);
            fields
        });

    text::keyword("struct")
        .padded()
        .ignore_then(primitives::identifier())
        .then(fields.delimited_by(just('{').padded(), just('}').padded()))
        .map(|(name, fields)| StructDef { name, fields })
}

#[cfg(test)]
mod tests {
    use super::*;
    use indoc::indoc;

    macro_rules! assert_struct_snapshot {
        ($code:expr) => {{
            let parsed = parser()
                .parse(indoc! { $code }.with_context(starstream_types::ModuleId::ENTRY))
                .into_result()
                .expect("struct should parse");

            insta::with_settings!({
                description => format!("Code:\n\n{}", indoc! { $code }),
                omit_expression => true,
                prepend_module_to_snapshot => true,
            }, {
                insta::assert_debug_snapshot!(parsed);
            });
        }};
    }

    #[test]
    fn struct_single_field() {
        assert_struct_snapshot!("struct Point { x: i64 }");
    }

    #[test]
    fn struct_multiple_fields() {
        assert_struct_snapshot!("struct Point { x: i64, y: i64 }");
    }
}
