use chumsky::prelude::*;
use starstream_types::{
    Block, FunctionExport, TypeAnnotation,
    ast::{FunctionDef, FunctionParam},
};

use crate::parser::{
    comment,
    context::{Extra, ParserInput},
    primitives, type_annotation,
};

fn parameter<'a>() -> impl Parser<'a, ParserInput<'a>, FunctionParam, Extra<'a>> {
    let ws = comment::comments_and_whitespace();

    ws.clone()
        .then(
            text::keyword("pub")
                .then(ws.clone())
                .map(|(kw, _)| kw)
                .or_not(),
        )
        .then(primitives::identifier())
        .then(ws.clone())
        .then_ignore(just(':'))
        .then(ws.clone())
        .then(type_annotation::parser().boxed())
        .then(ws)
        .map(|((((((_, public), name), _), _), ty), _)| FunctionParam {
            public: public.is_some(),
            name,
            ty,
        })
}

fn parameter_list<'a>() -> impl Parser<'a, ParserInput<'a>, Vec<FunctionParam>, Extra<'a>> {
    let ws = comment::comments_and_whitespace();

    let sep = ws.clone().then(just(',')).then(ws.clone());

    ws.clone()
        .then(
            parameter()
                .separated_by(sep)
                .allow_trailing()
                .collect::<Vec<_>>(),
        )
        .then(ws)
        .map(|((_, params), _)| params)
        .delimited_by(just('(').padded(), just(')').padded())
}

fn return_type<'a>() -> impl Parser<'a, ParserInput<'a>, Option<TypeAnnotation>, Extra<'a>> {
    just("->")
        .padded()
        .ignore_then(type_annotation::parser().boxed())
        .or_not()
}

// Note: FunctionDef's export is not parsed, always None.
// Maybe splitting another struct out is cleaner long-term?
pub fn function<'a>(
    block: impl Parser<'a, ParserInput<'a>, Block, Extra<'a>>,
) -> impl Parser<'a, ParserInput<'a>, FunctionDef, Extra<'a>> {
    text::keyword("fn")
        .padded()
        .ignore_then(primitives::identifier())
        .then(parameter_list())
        .then(return_type())
        .then(block)
        .map(|(((name, params), return_type), body)| FunctionDef {
            export: None,
            name,
            params,
            return_type,
            body,
        })
}

/// Parse `function_definition` grammar node.
///
/// Like `script fn foo(bar: i32) -> i32 { bar }`.
pub fn function_with_export<'a>(
    block: impl Parser<'a, ParserInput<'a>, Block, Extra<'a>>,
) -> impl Parser<'a, ParserInput<'a>, FunctionDef, Extra<'a>> {
    function_export()
        .padded()
        .or_not()
        .then(function(block))
        .map(|(export, func)| FunctionDef { export, ..func })
}

fn function_export<'a>() -> impl Parser<'a, ParserInput<'a>, FunctionExport, Extra<'a>> {
    choice((text::keyword("script").map(|_| FunctionExport::Script),))
}

#[cfg(test)]
mod tests {
    use super::*;
    use indoc::indoc;

    macro_rules! assert_function_snapshot {
        ($code:expr) => {{
            let (_, block, _) = $crate::parser::recursives();
            let parsed = function_with_export(block)
                .parse(indoc! { $code }.with_context(starstream_types::ModuleId::ENTRY))
                .into_result()
                .expect("function should parse");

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
    fn function_simple() {
        assert_function_snapshot!("fn foo() {}");
    }

    #[test]
    fn function_with_params() {
        assert_function_snapshot!("fn add(a: i64, b: i64) -> i64 { a }");
    }

    #[test]
    fn function_with_tuple_types() {
        assert_function_snapshot!("fn pair(input: (i64, bool)) -> (bool, i64) { input }");
    }

    #[test]
    fn function_with_public_param() {
        assert_function_snapshot!("fn reveal(pub value: i64) -> i64 { value }");
    }

    #[test]
    fn function_script_export() {
        assert_function_snapshot!("script fn main() {}");
    }

    #[test]
    fn public_function_modifier_rejected() {
        let (_, block, _) = crate::parser::recursives();
        assert!(
            function_with_export(block)
                .parse("pub fn value() {}".with_context(starstream_types::ModuleId::ENTRY))
                .into_result()
                .is_err()
        );
    }
}
