use chumsky::prelude::*;
use starstream_types::ast::{EnumDef, EnumVariant, EnumVariantPayload, StructField};

use crate::parser::{
    comment,
    context::{Extra, ParserInput},
    primitives, type_annotation,
};

pub fn parser<'a>() -> impl Parser<'a, ParserInput<'a>, EnumDef, Extra<'a>> {
    let type_parser = type_annotation::parser().boxed();

    let comments_padding = comment::comments_and_whitespace();
    let comma_sep = comments_padding
        .clone()
        .then(just(','))
        .then(comments_padding.clone());

    let tuple_payload = comments_padding
        .clone()
        .then(
            type_parser
                .clone()
                .separated_by(comma_sep.clone())
                .allow_trailing()
                .collect::<Vec<_>>(),
        )
        .then(comments_padding.clone())
        .map(|((_, items), _)| items)
        .delimited_by(just('(').padded(), just(')').padded())
        .map(EnumVariantPayload::Tuple);

    let struct_field = primitives::identifier()
        .then(comments_padding.clone())
        .then_ignore(just(':'))
        .then(comments_padding.clone())
        .then(type_parser)
        .map_with(|(((name, _), _), ty), extra| StructField {
            name,
            ty,
            span: extra.span(),
        });

    let struct_payload = comments_padding
        .clone()
        .then(
            struct_field
                .separated_by(comma_sep)
                .allow_trailing()
                .collect::<Vec<_>>(),
        )
        .then(comments_padding.clone())
        .map(|((_, fields), _)| fields)
        .delimited_by(just('{').padded(), just('}').padded())
        .map(EnumVariantPayload::Struct);

    let payload = choice((struct_payload, tuple_payload))
        .or_not()
        .map(|p| p.unwrap_or(EnumVariantPayload::Unit))
        .boxed();

    // Parse variant body: name with optional payload (boxed to allow cloning)
    let variant_body = primitives::identifier()
        .then(comments_padding.clone())
        .then(payload)
        .map_with(|((name, _), payload), extra| EnumVariant {
            name,
            payload,
            span: extra.span(),
        })
        .boxed();

    // Variant with mandatory comma (handles inline comments before and after comma)
    let variant_with_comma = comments_padding
        .clone()
        .then(variant_body.clone())
        .then(comments_padding.clone())
        .then(just(',').padded().then(comments_padding.clone()))
        .map(|(((_, variant), _), _)| variant);

    // Last variant without trailing comma
    let last_variant = comments_padding
        .clone()
        .then(variant_body)
        .then(comments_padding.clone())
        .map(|((_, variant), _)| variant);

    // Variants: zero or more with commas, optionally one without, plus any trailing comments
    let variants = variant_with_comma
        .repeated()
        .collect::<Vec<_>>()
        .then(last_variant.or_not())
        .then(comments_padding)
        .map(|((mut variants, last), _)| {
            variants.extend(last);
            variants
        });

    text::keyword("enum")
        .padded()
        .ignore_then(primitives::identifier())
        .then(variants.delimited_by(just('{').padded(), just('}').padded()))
        .map(|(name, variants)| EnumDef { name, variants })
}

#[cfg(test)]
mod tests {
    use super::*;
    use indoc::indoc;

    macro_rules! assert_enum_snapshot {
        ($code:expr) => {{
            let parsed = parser()
                .parse(indoc! { $code }.with_context(starstream_types::ModuleId::ENTRY))
                .into_result()
                .expect("enum should parse");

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
    fn enum_unit_variants() {
        assert_enum_snapshot!("enum Color { Red, Green, Blue }");
    }

    #[test]
    fn enum_tuple_variants() {
        assert_enum_snapshot!("enum Option { Some(i64), None }");
    }

    #[test]
    fn enum_struct_variants() {
        assert_enum_snapshot!("enum Result { Ok { value: i64 }, Err { msg: i64 } }");
    }
}
