use super::{TypecheckOptions, typecheck_program};
use indoc::indoc;
use miette::{GraphicalReportHandler, GraphicalTheme, NamedSource, Report};
use std::fmt::Write;

/// Parse the provided snippet, run type-checking, and snapshot the rendered
/// diagnostics or inference trees for regression testing.
macro_rules! assert_typecheck_snapshot {
    ($code:expr) => {{
        let source = indoc! { $code };
        let parse_output = crate::parser::parse_program(source);
        let named = NamedSource::new("test.star", source.to_string()).with_language("starstream");
        let mut rendered = String::new();

        let result: Result<(), miette::Error> = (|| {
            if !parse_output.errors().is_empty() {
                for error in parse_output.errors {
                    let report = Report::new(error).with_source_code(named.clone());
                    rendered.push_str(&render_report(&report)?);
                    rendered.push('\n');
                }
            } else {
                let program = parse_output
                    .into_program()
                    .expect("parser succeeded but returned no program");

                match typecheck_program(&program, TypecheckOptions { capture_traces: true }) {
                    Ok(success) => {
                        for warning in &success.warnings {
                            let report =
                                Report::new(warning.clone()).with_source_code(named.clone());
                            rendered.push_str(&render_report(&report)?);
                            rendered.push('\n');
                        }
                        if success.warnings.is_empty() {
                            write!(rendered, "{}", success.display_traces()).unwrap();
                        }
                    }
                    Err(failure) => {
                        for warning in failure.warnings {
                            let report =
                                Report::new(warning).with_source_code(named.clone());
                            rendered.push_str(&render_report(&report)?);
                            rendered.push('\n');
                        }
                        for error in failure.errors {
                            let report =
                                Report::new(error).with_source_code(named.clone());
                            rendered.push_str(&render_report(&report)?);
                            rendered.push('\n');
                        }
                    }
                }
            }
            Ok(())
        })();

        if let Err(err) = result {
            panic!("failed to render diagnostic: {err}");
        }

        insta::with_settings!(
            {
                description => format!("Source:\n\n{}", source),
                omit_expression => true,
                prepend_module_to_snapshot => true,
            },
            {
                insta::assert_snapshot!(rendered);
            }
        );
    }};
}

/// Render a `miette` report into a trimmed string for inclusion in snapshots.
fn render_report(report: &Report) -> miette::Result<String> {
    let mut rendered = String::new();
    GraphicalReportHandler::new_themed(GraphicalTheme::none())
        .with_links(false)
        .render_report(&mut rendered, report.as_ref())
        .map_err(|err| miette::miette!("failed to render diagnostic: {err}"))?;
    Ok(rendered.trim_end_matches('\n').to_string())
}

#[test]
fn let_binding_traces() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let answer = 42;
            let foo: i64 = 10;
            let bar: bool = false;
            let baz: i8 = 2;
        }
        "#
    );
}

#[test]
fn irrefutable_let_pattern() {
    assert_typecheck_snapshot!(
        r#"
        fn swap(pair: (i64, bool)) -> (bool, i64) {
            let (number, flag) = pair;
            (flag, number)
        }
        "#
    );
}

#[test]
fn refutable_let_pattern_requires_else() {
    assert_typecheck_snapshot!(
        r#"
        fn unwrap(result: Result<i64, i64>) -> i64 {
            let Result::Ok(value) = result;
            value
        }
        "#
    );
}

#[test]
fn let_else_pattern() {
    assert_typecheck_snapshot!(
        r#"
        fn unwrap_or_return(result: Result<i64, i64>) -> i64 {
            let Result::Ok(value) = result else { return 0; };
            value
        }
        "#
    );
}

#[test]
fn let_else_must_diverge() {
    assert_typecheck_snapshot!(
        r#"
        fn invalid(result: Result<i64, i64>) {
            let Result::Ok(value) = result else { let fallback = 0; };
        }
        "#
    );
}

#[test]
fn let_else_return_does_not_cover_success_path() {
    assert_typecheck_snapshot!(
        r#"
        fn invalid(result: Result<i64, i64>) -> i64 {
            let Result::Ok(value) = result else { return 0; };
        }
        "#
    );
}

#[test]
fn binary_add_traces() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let left = 1;
            let right = 2;
            let total = left + right;
        }
        "#
    );
}

#[test]
fn if_branch_traces() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let mut score = 10;
            if (score > 5) {
                score = score + 1;
            }
        }
        "#
    );
}

#[test]
fn while_loop_traces() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let mut counter = 0;
            while (counter < 3) {
                counter = counter + 1;
            }
        }
        "#
    );
}

#[test]
fn struct_literals_and_field_access() {
    assert_typecheck_snapshot!(
        r#"
        struct Point {
            x: i64,
            y: i64,
        }

        fn total(point: Point) -> i64 {
            let translated = Point {
                x: point.x + 1,
                y: point.y + 1,
            };

            translated.x + translated.y
        }
        "#
    );
}

#[test]
fn enum_struct_pattern_punning() {
    assert_typecheck_snapshot!(
        r#"
        struct Point {
            x: i64,
        }

        enum Message {
            Ping,
            Pong {
                x: i64,
            },
        }

        fn add(a: Point, b: Message) -> i64 {
            match b {
                Message::Ping => {
                    a.x
                },
                Message::Pong { x } => {
                    x + a.x
                },
            }
        }
        "#
    );
}

#[test]
fn enum_match_inference() {
    assert_typecheck_snapshot!(
        r#"
        enum Message {
            Ping,
            Pong(i64),
        }

        fn respond(msg: Message) -> i64 {
            match msg {
                Message::Ping => {
                    0
                },
                Message::Pong(value) => {
                    value
                },
            }
        }
        "#
    );
}

#[test]
fn struct_literal_missing_field_error() {
    assert_typecheck_snapshot!(
        r#"
        struct Point {
            x: i64,
            y: i64,
        }

        fn bad() {
            let value = Point { x: 1 };
        }
        "#
    );
}

#[test]
fn reports_type_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let flag = true;
            let x = flag + 1;
        }
        "#
    );
}

#[test]
fn reports_immutable_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let flag = true;
            flag = false;
        }
        "#
    );
}

#[test]
fn reports_let_annotation_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let wrong: bool = 1;
        }
        "#
    );
}

#[test]
fn reports_let_annotation_error_through_variable() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let count = 1;
            let wrong: bool = count;
        }
        "#
    );
}

#[test]
fn unknown_variable_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            missing;
        }
        "#
    );
}

#[test]
fn redeclaration_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let value = 1;
            let value = 2;
        }
        "#
    );
}

#[test]
fn assignment_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let mut value: i64 = 0;
            value = true;
        }
        "#
    );
}

#[test]
fn unary_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let bad = -true;
        }
        "#
    );
}

#[test]
fn unary_not_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let bad = !42;
        }
        "#
    );
}

#[test]
fn condition_not_bool_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            if (1) {
                ()
            }
        }
        "#
    );
}

#[test]
fn return_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        fn compute() -> i64 {
            return true;
        }
        "#
    );
}

#[test]
fn missing_return_error() {
    assert_typecheck_snapshot!(
        r#"
        fn compute() -> i64 {
            let value = 1;
        }
        "#
    );
}

#[test]
fn missing_return_after_conditional_return() {
    assert_typecheck_snapshot!(
        r#"
        fn compute(flag: bool) -> i64 {
            if (flag) {
                return 1;
            }
            let value = 2;
        }
        "#
    );
}

#[test]
fn missing_return_after_loop_return() {
    assert_typecheck_snapshot!(
        r#"
        fn compute(flag: bool) -> i64 {
            while (flag) {
                return 1;
            }
        }
        "#
    );
}

#[test]
fn return_on_every_path_in_tail() {
    assert_typecheck_snapshot!(
        r#"
        fn branches(flag: bool) -> i64 {
            if (flag) {
                return 1;
            } else {
                return 2;
            }
        }

        fn chain(x: i64) -> i64 {
            if (x == 0) {
                return 1;
            } else if (x == 1) {
                return 2;
            } else {
                return 3;
            }
        }

        fn arms(x: i64) -> i64 {
            match x {
                0 => {
                    return 1;
                },
                _ => {
                    return 2;
                },
            }
        }

        fn block() -> i64 {
            {
                return 1;
            }
        }
        "#
    );
}

#[test]
fn tail_if_without_else_missing_return_error() {
    // `unit` is fine: an `if` without `else` evaluates to `()`.
    assert_typecheck_snapshot!(
        r#"
        fn compute(flag: bool) -> i64 {
            if (flag) {
                return 1;
            }
        }

        fn chain(x: i64) -> i64 {
            if (x == 0) {
                return 1;
            } else if (x == 1) {
                return 2;
            }
        }

        fn unit(flag: bool) {
            if (flag) {
                return;
            }
        }
        "#
    );
}

#[test]
fn if_without_else_value_error() {
    assert_typecheck_snapshot!(
        r#"
        fn tail(flag: bool) -> i64 {
            if (flag) {
                42
            }
        }

        fn in_let(flag: bool) -> i64 {
            let x: i64 = if (flag) {
                42
            };
            x
        }

        fn statement(flag: bool) -> i64 {
            if (flag) {
                42
            }
            0
        }
        "#
    );
}

#[test]
fn if_branch_mismatch_with_integer_literal_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test(flag: bool) {
            let x = if (flag) {
                1
            } else {
                true
            };
        }
        "#
    );
}

#[test]
fn return_on_every_path() {
    assert_typecheck_snapshot!(
        r#"
        abi Foo {
            effect Hello();
        }

        fn branches(flag: bool) -> i64 {
            if (flag) {
                return 1;
            } else {
                return 2;
            };
        }

        fn handled() -> i64 {
            try {
                return 1;
            } with Hello() { }
        }
        "#
    );
}

#[test]
fn unknown_type_annotation_error() {
    assert_typecheck_snapshot!(
        r#"
        fn takes(value: Missing) {
            value;
        }
        "#
    );
}

#[test]
fn type_already_defined_error() {
    assert_typecheck_snapshot!(
        r#"
        struct Point {
            x: i64,
        }

        struct Point {
            x: i64,
        }

        fn noop() { }
        "#
    );
}

#[test]
fn duplicate_struct_field_error() {
    assert_typecheck_snapshot!(
        r#"
        struct Point {
            x: i64,
            x: i64,
        }
        "#
    );
}

#[test]
fn duplicate_enum_variant_error() {
    assert_typecheck_snapshot!(
        r#"
        enum Message {
            Ping,
            Ping,
        }
        "#
    );
}

#[test]
fn unknown_struct_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            Missing {
                value: 1,
            };
        }
        "#
    );
}

#[test]
fn unknown_enum_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            Missing::Value;
        }
        "#
    );
}

#[test]
fn unknown_struct_field_error() {
    assert_typecheck_snapshot!(
        r#"
        struct Point {
            x: i64,
        }

        fn test() {
            Point {
                x: 1,
                y: 2,
            };
        }
        "#
    );
}

#[test]
fn duplicate_struct_literal_field_error() {
    assert_typecheck_snapshot!(
        r#"
        struct Point {
            x: i64,
        }

        fn test() {
            Point {
                x: 1,
                x: 2,
            };
        }
        "#
    );
}

#[test]
fn struct_literal_field_type_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        struct Point {
            x: i64,
        }

        fn test() {
            Point {
                x: true,
            };
        }
        "#
    );
}

#[test]
fn field_access_not_struct_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let value = 5;
            value.field;
        }
        "#
    );
}

#[test]
fn field_access_unknown_field_error() {
    assert_typecheck_snapshot!(
        r#"
        struct Point {
            x: i64,
        }

        fn test() {
            let point = Point {
                x: 0,
            };

            point.y;
        }
        "#
    );
}

#[test]
fn unknown_enum_variant_error() {
    assert_typecheck_snapshot!(
        r#"
        enum Message {
            Ping,
        }

        fn test() {
            Message::Pong;
        }
        "#
    );
}

#[test]
fn enum_payload_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        enum Message {
            Ping(i64),
        }

        fn test() {
            Message::Ping();
        }
        "#
    );
}

#[test]
fn unknown_struct_pattern_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            match 0 {
                Missing::Value => {
                    ()
                },
            }
        }
        "#
    );
}

#[test]
fn pattern_enum_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        enum First {
            Alpha,
        }

        enum Second {
            Beta,
        }

        fn test(value: First) {
            match value {
                Second::Beta => {
                    ()
                },
            }
        }
        "#
    );
}

#[test]
fn struct_field_order_preserved() {
    assert_typecheck_snapshot!(
        r#"
        struct User {
            name: i64,
            age: i64,
            email: i64,
        }

        struct ZOrder {
            z: i64,
            a: i64,
        }

        fn test() {
            let u = User {
                name: 1,
                age: 2,
                email: 3,
            };
            let z = ZOrder {
                z: 1,
                a: 2,
            };
        }
        "#
    );
}

#[test]
fn non_exhaustive_match_error() {
    assert_typecheck_snapshot!(
        r#"
        enum Color {
            Red,
            Green,
            Blue,
            Yellow(i64, i64),
        }

        fn test(c: Color) {
            match c {
                Color::Red => {
                    0
                },
                Color::Green => {
                    1
                },
            }
        }
        "#
    );
}

#[test]
fn exhaustive_match_with_wildcard() {
    assert_typecheck_snapshot!(
        r#"
        enum Color {
            Red,
            Green,
            Blue,
        }

        fn test(c: Color) -> i64 {
            match c {
                Color::Red => {
                    0
                },
                _ => {
                    1
                },
            }
        }
        "#
    );
}

#[test]
fn unreachable_pattern_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test(o: Option<i64>) -> i64 {
            match o {
                _ => {
                    0
                },
                Option::None => {
                    1
                },
            }
        }
        "#
    );
}

#[test]
fn exhaustive_match_all_variants() {
    assert_typecheck_snapshot!(
        r#"
        fn test(r: Result<i64, i64>) -> i64 {
            match r {
                Result::Ok(value) => {
                    value
                },
                Result::Err(code) => {
                    0 - code
                },
            }
        }
        "#
    );
}

#[test]
fn exhaustive_match_with_struct_payload() {
    assert_typecheck_snapshot!(
        r#"
        struct Point {
            x: i64,
            y: i64,
        }

        enum Shape {
            Circle(i64),
            Rectangle { width: i64, height: i64 },
        }

        fn test(s: Shape) -> i64 {
            match s {
                Shape::Circle(radius) => {
                    radius
                },
                Shape::Rectangle { width, height } => {
                    width + height
                },
            }
        }
        "#
    );
}

#[test]
fn tuple_expression_and_annotation() {
    assert_typecheck_snapshot!(
        r#"
        fn swap(pair: (i64, bool)) -> (bool, i64) {
            match pair {
                (a, b) => {
                    (b, a)
                },
            }
        }
        "#
    );
}

#[test]
fn tuple_pattern_arity_mismatch() {
    assert_typecheck_snapshot!(
        r#"
        fn test(pair: (i64, bool)) -> i64 {
            match pair {
                (a, b, c) => {
                    a
                },
            }
        }
        "#
    );
}

#[test]
fn tuple_pattern_on_non_tuple() {
    assert_typecheck_snapshot!(
        r#"
        fn test(value: i64) -> i64 {
            match value {
                (a, b) => {
                    a
                },
            }
        }
        "#
    );
}

#[test]
fn match_tuple_of_bools_non_exhaustive() {
    assert_typecheck_snapshot!(
        r#"
        fn test(pair: (bool, bool)) -> i64 {
            match pair {
                (true, true) => {
                    1
                },
            }
        }
        "#
    );
}

#[test]
fn match_tuple_of_bools_exhaustive() {
    assert_typecheck_snapshot!(
        r#"
        fn test(pair: (bool, bool)) -> i64 {
            match pair {
                (true, _) => {
                    1
                },
                (false, _) => {
                    0
                },
            }
        }
        "#
    );
}

#[test]
fn nested_tuple_pattern_binds_inner_types() {
    assert_typecheck_snapshot!(
        r#"
        fn test(value: ((i64, bool), i64) ) -> i64 {
            match value {
                ((n, flag), m) => {
                    if (flag) {
                        n
                    } else {
                        m
                    }
                },
            }
        }
        "#
    );
}

#[test]
fn match_unit_exhaustive() {
    assert_typecheck_snapshot!(
        r#"
        fn alone() -> i64 {
            match () {
                () => {
                    1
                },
            }
        }

        fn in_tuple(b: bool) -> i64 {
            match (b, ()) {
                (true, ()) => {
                    1
                },
                (false, ()) => {
                    0
                },
            }
        }
        "#
    );
}

#[test]
fn match_unit_then_wildcard_unreachable_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() -> i64 {
            match () {
                () => {
                    1
                },
                _ => {
                    0
                },
            }
        }
        "#
    );
}

#[test]
fn match_bool_literal_exhaustive() {
    assert_typecheck_snapshot!(
        r#"
        fn test(b: bool) -> i64 {
            match b {
                true => {
                    1
                },
                false => {
                    0
                },
            }
        }
        "#
    );
}

#[test]
fn match_bool_literal_non_exhaustive() {
    assert_typecheck_snapshot!(
        r#"
        fn test(b: bool) -> i64 {
            match b {
                true => {
                    1
                },
            }
        }
        "#
    );
}

#[test]
fn match_int_literal_needs_wildcard() {
    assert_typecheck_snapshot!(
        r#"
        fn test(n: i64) -> i64 {
            match n {
                0 => {
                    100
                },
                1 => {
                    200
                },
            }
        }
        "#
    );
}

#[test]
fn match_int_literal_with_wildcard() {
    assert_typecheck_snapshot!(
        r#"
        fn test(n: i64) -> i64 {
            match n {
                0 => {
                    100
                },
                1 => {
                    200
                },
                _ => {
                    0
                },
            }
        }
        "#
    );
}

#[test]
fn match_int_literal_takes_scrutinee_type() {
    assert_typecheck_snapshot!(
        r#"
        fn test(n: u8) -> u8 {
            match n {
                1 => {
                    10
                },
                _ => {
                    0
                },
            }
        }
        "#
    );
}

#[test]
fn match_int_literal_out_of_range_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test(n: u8) -> u8 {
            match n {
                300 => {
                    10
                },
                _ => {
                    0
                },
            }
        }
        "#
    );
}

#[test]
fn call_expression_traces() {
    assert_typecheck_snapshot!(
        r#"
        fn add(a: i64, b: i64) -> i64 {
            a + b
        }

        fn test() {
            let result = add(1, 2);
        }
        "#
    );
}

#[test]
fn call_expression_no_args() {
    assert_typecheck_snapshot!(
        r#"
        fn greet() -> i64 {
            42
        }

        fn test() {
            let value = greet();
        }
        "#
    );
}

#[test]
fn call_expression_chained() {
    assert_typecheck_snapshot!(
        r#"
        fn double(n: i64) -> i64 {
            n + n
        }

        fn test() {
            let value = double(double(5));
        }
        "#
    );
}

#[test]
fn call_not_a_function_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let value = 42;
            value();
        }
        "#
    );
}

#[test]
fn call_arity_mismatch_too_few_error() {
    assert_typecheck_snapshot!(
        r#"
        fn add(a: i64, b: i64) -> i64 {
            a + b
        }

        fn test() {
            add(1);
        }
        "#
    );
}

#[test]
fn call_arity_mismatch_too_many_error() {
    assert_typecheck_snapshot!(
        r#"
        fn add(a: i64, b: i64) -> i64 {
            a + b
        }

        fn test() {
            add(1, 2, 3);
        }
        "#
    );
}

#[test]
fn call_argument_type_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        fn square(n: i64) -> i64 {
            n * n
        }

        fn test() {
            square(true);
        }
        "#
    );
}

#[test]
fn duplicate_function_error() {
    assert_typecheck_snapshot!(
        r#"
        fn add(a: i64, b: i64) -> i64 {
            a + b
        }

        fn add(x: i64) -> i64 {
            x
        }
        "#
    );
}

#[test]
fn abi_emit_traces() {
    assert_typecheck_snapshot!(
        r#"
        abi Events {
            event Transfer(sender: i64, to: i64, amount: i64);
            event Log(message: i64);
        }

        fn transfer(sender: i64, to: i64, amount: i64) {
            emit Transfer(sender, to, amount);
            emit Log(amount);
        }
        "#
    );
}

#[test]
fn emit_unknown_event_error() {
    assert_typecheck_snapshot!(
        r#"
        fn main() {
            emit UnknownEvent(42);
        }
        "#
    );
}

#[test]
fn emit_arity_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        abi Events {
            event Transfer(sender: i64, to: i64);
        }

        fn main() {
            emit Transfer(1);
        }
        "#
    );
}

#[test]
fn emit_type_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        abi Events {
            event Transfer(sender: i64, to: i64);
        }

        fn main() {
            emit Transfer(1, true);
        }
        "#
    );
}

#[test]
fn unknown_import_package_error() {
    assert_typecheck_snapshot!(
        r#"
        import { something } from foo:bar/baz;

        fn main() {}
        "#
    );
}

#[test]
fn unknown_import_interface_error() {
    assert_typecheck_snapshot!(
        r#"
        import { something } from starstream:std/nonexistent;

        fn main() {}
        "#
    );
}

#[test]
fn unknown_import_function_error() {
    assert_typecheck_snapshot!(
        r#"
        import { nonexistent } from starstream:std/cardano;

        fn main() {}
        "#
    );
}

#[test]
fn runtime_requires_runtime_error() {
    assert_typecheck_snapshot!(
        r#"
        fn pure_fn() -> i64 {
            42
        }

        fn main() {
            let x = runtime pure_fn();
        }
        "#
    );
}

#[test]
fn runtime_without_keyword_error() {
    assert_typecheck_snapshot!(
        r#"
        import { blockHeight } from starstream:std/cardano;

        fn main() {
            let x = blockHeight();
        }
        "#
    );
}

#[test]
fn namespace_import_runtime_call() {
    assert_typecheck_snapshot!(
        r#"
        import cardano from starstream:std/cardano;

        fn main() {
            let x = runtime cardano::blockHeight();
        }
        "#
    );
}

#[test]
fn namespace_import_without_runtime_error() {
    assert_typecheck_snapshot!(
        r#"
        import cardano from starstream:std/cardano;

        fn main() {
            let x = cardano::blockHeight();
        }
        "#
    );
}

#[test]
fn namespace_unknown_function_error() {
    assert_typecheck_snapshot!(
        r#"
        import cardano from starstream:std/cardano;

        fn main() {
            let x = cardano::nonexistent();
        }
        "#
    );
}

#[test]
fn local_assignment_without_disclose_ok() {
    assert_typecheck_snapshot!(
        r#"
        fn main() {
            let mut counter: i64 = 0;
            counter = 1;
        }
        "#
    );
}

#[test]
fn storage_assignment_with_disclose_ok() {
    assert_typecheck_snapshot!(
        r#"
        utxo Counter {
            storage {
                let mut counter: i64;
            }

            main fn update(nextCounter: i64) {
                counter = disclose(nextCounter);
            }
        }
        "#
    );
}

#[test]
fn storage_assignment_without_disclose_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Counter {
            storage {
                let mut counter: i64;
            }

            main fn update(nextCounter: i64) {
                counter = nextCounter;
            }
        }
        "#
    );
}

#[test]
fn storage_assignment_literal_without_disclose_ok() {
    assert_typecheck_snapshot!(
        r#"
        utxo Counter {
            storage {
                let mut counter: i64;
            }

            main fn update() {
                counter = 1;
            }
        }
        "#
    );
}

#[test]
fn disclose_private_value_does_not_warn() {
    assert_typecheck_snapshot!(
        r#"
        fn main() {
            let x = 1;
            let _y = disclose(x);
        }
        "#
    );
}

#[test]
fn disclose_public_value_warns() {
    assert_typecheck_snapshot!(
        r#"
        utxo Counter {
            storage {
                let mut counter: i64;
            }

            main fn update() {
                counter = disclose(counter + 1);
            }
        }
        "#
    );
}

#[test]
fn required_storage_disclose_does_not_warn() {
    assert_typecheck_snapshot!(
        r#"
        utxo Counter {
            storage {
                let mut counter: i64;
            }

            main fn update(nextCounter: i64) {
                counter = (disclose(nextCounter));
            }
        }
        "#
    );
}

#[test]
fn nested_storage_disclose_warns_once() {
    assert_typecheck_snapshot!(
        r#"
        utxo Counter {
            storage {
                let mut counter: i64;
            }

            main fn update(nextCounter: i64) {
                counter = disclose(disclose(nextCounter));
            }
        }
        "#
    );
}

#[test]
fn warning_and_error_are_both_returned() {
    assert_typecheck_snapshot!(
        r#"
        utxo Counter {
            storage {
                let mut counter: i64;
            }

            main fn update(nextCounter: i64) {
                let _tmp = disclose(counter);
                counter = nextCounter;
            }
        }
        "#
    );
}

#[test]
fn storage_assignment_from_storage_expression_without_disclose_ok() {
    assert_typecheck_snapshot!(
        r#"
        utxo Counter {
            storage {
                let mut counter: i64;
            }

            main fn update() {
                counter = counter + 1;
            }
        }
        "#
    );
}

#[test]
fn storage_assignment_from_private_local_with_disclose_ok() {
    assert_typecheck_snapshot!(
        r#"
        utxo Counter {
            storage {
                let mut multiplier: i64;
            }

            main fn update(x: i64, y: i64) {
                let w = x + y;
                multiplier = disclose(w);
            }
        }
        "#
    );
}

#[test]
fn storage_assignment_from_public_local_without_disclose_ok() {
    assert_typecheck_snapshot!(
        r#"
        utxo Counter {
            storage {
                let mut multiplier: i64;
            }

            main fn update(x: i64, y: i64) {
                let pub w = disclose(x + y);
                multiplier = w;
            }
        }
        "#
    );
}

#[test]
fn public_local_requires_public_initializer_error() {
    assert_typecheck_snapshot!(
        r#"
        fn main(x: i64, y: i64) {
            let pub w = x + y;
        }
        "#
    );
}

#[test]
fn assignment_to_public_local_from_private_error() {
    assert_typecheck_snapshot!(
        r#"
        fn main(pub x: i64, y: i64) {
            let pub mut w = x;
            w = y;
        }
        "#
    );
}

#[test]
fn unknown_namespace_lowercase_error() {
    assert_typecheck_snapshot!(
        r#"
        fn main() {
            let x = cardano::blockHeight();
        }
        "#
    );
}

// ========== Option<T> and Result<T, E> prelude types ==========

#[test]
fn option_some_constructor() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x = Option::Some(42);
        }
        "#
    );
}

#[test]
fn option_none_constructor() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x = Option::None;
        }
        "#
    );
}

#[test]
fn option_explicit_annotation() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x: Option<i64> = Option::Some(42);
        }
        "#
    );
}

#[test]
fn option_missing_generic_args_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x: Option = Option::Some(42);
        }
        "#
    );
}

#[test]
fn option_pattern_matching() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x = Option::Some(42);
            let y = match x {
                Option::Some(v) => {
                    v
                },
                Option::None => {
                    0
                },
            };
        }
        "#
    );
}

#[test]
fn result_ok_constructor() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x = Result::Ok(42);
        }
        "#
    );
}

#[test]
fn result_err_constructor() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x = Result::Err(false);
        }
        "#
    );
}

#[test]
fn result_explicit_annotation() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x: Result<i64, bool> = Result::Ok(42);
        }
        "#
    );
}

#[test]
fn result_pattern_matching() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x: Result<i64, bool> = Result::Ok(42);
            let y = match x {
                Result::Ok(v) => {
                    v
                },
                Result::Err(e) => {
                    0
                },
            };
        }
        "#
    );
}

#[test]
fn option_wrong_arity() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x: Option<i64, bool> = Option::Some(42);
        }
        "#
    );
}

#[test]
fn user_type_cannot_shadow_prelude() {
    assert_typecheck_snapshot!(
        r#"
        enum Option {
            A,
            B,
        }
        "#
    );
}

// ── if ... is ────────────────────────────────────────────────────────────────

#[test]
fn if_is_narrowing_with_method_call() {
    assert_typecheck_snapshot!(
        r#"
        abi TokenAbi {
            fn transfer(amount: i64) -> bool;
        }

        fn test(x: Utxo) {
            if x is TokenAbi {
                x.transfer(100);
            }
        }
        "#
    );
}

#[test]
fn if_is_chain_different_abis() {
    assert_typecheck_snapshot!(
        r#"
        abi AbiA {
            fn foo() -> i64;
        }

        abi AbiB {
            fn bar() -> bool;
        }

        fn test(x: Utxo) {
            if x is AbiA {
                x.foo();
            } else if x is AbiB {
                x.bar();
            }
        }
        "#
    );
}

#[test]
fn if_is_non_utxo_error() {
    assert_typecheck_snapshot!(
        r#"
        abi MyAbi {
            fn foo() -> i64;
        }

        fn test(x: i64) {
            if x is MyAbi {
                x.foo();
            }
        }
        "#
    );
}

#[test]
fn if_is_unknown_abi_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test(x: Utxo) {
            if x is NonExistentAbi {
            }
        }
        "#
    );
}

#[test]
fn if_is_unknown_method_error() {
    assert_typecheck_snapshot!(
        r#"
        abi MyAbi {
            fn transfer(amount: i64) -> bool;
        }

        fn test(x: Utxo) {
            if x is MyAbi {
                x.nonexistent();
            }
        }
        "#
    );
}

#[test]
fn if_is_linear_violation_error() {
    assert_typecheck_snapshot!(
        r#"
        abi MyAbi {
            fn transfer(amount: i64) -> bool;
            fn balance() -> i64;
        }

        fn test(x: Utxo) {
            if x is MyAbi {
                x.transfer(100);
                x.balance();
            }
        }
        "#
    );
}

#[test]
fn token_valid() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            storage {
                indexed let mut supply: u32;
                let mut owner: u64;
            }

            mint fn mint() {
                supply = 1;
            }

            burn fn burn() {
                supply = 0;
            }

            impl Token {
                fn attach(to: Utxo) {}
                fn detach(source: Utxo) {}
            }

            fn helper() {}
        }
        "#
    );
}

#[test]
fn utxo_upcast_to_root_utxo() {
    assert_typecheck_snapshot!(
        r#"
        utxo Holder {
            main fn new() {
                yield();
            }
        }

        script fn takes(u: Utxo) {}

        script fn early(flag: bool) -> Utxo {
            if (flag) {
                return Holder::new();
            }
            Holder::new()
        }

        script fn upcasts() -> Utxo {
            takes(Holder::new());
            let a: Utxo = Holder::new();
            takes(a);
            let mut b: Utxo = Holder::new();
            b = Holder::new();
            b
        }
        "#
    );
}

#[test]
fn utxo_no_implicit_downcast_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Holder {
            main fn new() {
                yield();
            }
        }

        script fn narrow(u: Utxo) {
            let h: Holder = u;
        }
        "#
    );
}

#[test]
fn utxo_upcast_between_concrete_utxos_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Holder {
            main fn new() {
                yield();
            }
        }

        utxo Other {
            main fn new() {
                yield();
            }
        }

        script fn takes(h: Holder) {}

        script fn wrong() {
            takes(Other::new());
        }
        "#
    );
}

#[test]
fn token_attach_detach_call() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            mint fn mint() {}

            impl Token {
                fn attach(to: Utxo) {}
                fn detach(source: Utxo) {}
            }
        }

        script fn move_token(source: Utxo, dest: Utxo) {
            let t = MyToken::mint();
            t.attach(source);
            t.detach(source);
            t.attach(dest);
        }
        "#
    );
}

#[test]
fn event_handle_param_error() {
    assert_typecheck_snapshot!(
        r#"
        abi Events {
            event Moved(source: Option<Utxo>);
        }
        "#
    );
}

#[test]
fn token_attach_typed_holder_error() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            mint fn mint() {}

            impl Token {
                fn attach(to: Utxo) {}
                fn detach(source: Utxo) {}
            }
        }

        utxo Holder {
            main fn new() {
                yield();
            }
        }

        script fn attach_typed() {
            let t = MyToken::mint();
            let h = Holder::new();
            t.attach(h);
        }
        "#
    );
}

#[test]
fn token_mint_takes_own_token_error() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            mint fn merge(a: MyToken) {}

            impl Token {
                fn attach(to: Utxo) {}
                fn detach(source: Utxo) {}
            }
        }
        "#
    );
}

#[test]
fn token_mint_takes_nested_own_token_error() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            mint fn merge(a: Option<MyToken>) {}

            impl Token {
                fn attach(to: Utxo) {}
                fn detach(source: Utxo) {}
            }
        }
        "#
    );
}

#[test]
fn token_hook_holder_by_value_error() {
    assert_typecheck_snapshot!(
        r#"
        abi Wallet {
            fn deposit();
        }

        fn keep(u: Utxo) {}

        token MyToken {
            mint fn mint() {}

            impl Token {
                fn attach(to: Utxo) {
                    if to is Wallet {
                        to.deposit();
                    }
                    keep(to);
                }
                fn detach(source: Utxo) {}
            }
        }
        "#
    );
}

#[test]
fn token_unknown_method_error() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            mint fn mint() {}

            impl Token {
                fn attach(to: Utxo) {}
                fn detach(source: Utxo) {}
            }
        }

        script fn go(to: Utxo) {
            let t = MyToken::mint();
            t.transfer(to);
        }
        "#
    );
}

#[test]
fn token_missing_mint_error() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            impl Token {
                fn attach(to: Utxo) {}
                fn detach(source: Utxo) {}
            }
        }
        "#
    );
}

#[test]
fn token_missing_impl_error() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            mint fn mint() {}
        }
        "#
    );
}

#[test]
fn token_duplicate_impl_error() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            mint fn mint() {}

            impl Token {
                fn attach(to: Utxo) {}
                fn detach(source: Utxo) {}
            }

            impl Token {
                fn attach(to: Utxo) {}
                fn detach(source: Utxo) {}
            }
        }
        "#
    );
}

#[test]
fn token_attach_wrong_signature_error() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            mint fn mint() {}

            impl Token {
                fn attach(to: i64) {}
                fn detach(source: Utxo) {}
            }
        }
        "#
    );
}

#[test]
fn token_mint_return_type_error() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            mint fn mint() -> u32 {
                0
            }

            impl Token {
                fn attach(to: Utxo) {}
                fn detach(source: Utxo) {}
            }
        }
        "#
    );
}

#[test]
fn token_reserved_abi_name_error() {
    assert_typecheck_snapshot!(
        r#"
        abi Token {
            fn attach(to: Utxo);
        }
        "#
    );
}

// ── impl <Abi> arity ─────────────────────────────────────────────────────────

#[test]
fn abi_impl_fewer_params_error() {
    assert_typecheck_snapshot!(
        r#"
        abi MyAbi {
            fn transfer(amount: i64);
        }

        utxo Foo {
            main fn new() {
                yield(MyAbi);
            }

            impl MyAbi {
                fn transfer() {}
            }
        }
        "#
    );
}

#[test]
fn abi_impl_extra_params_error() {
    assert_typecheck_snapshot!(
        r#"
        abi MyAbi {
            fn transfer(amount: i64);
        }

        utxo Foo {
            main fn new() {
                yield(MyAbi);
            }

            impl MyAbi {
                fn transfer(amount: i64, extra: i64) {}
            }
        }
        "#
    );
}

// ── match arm structural unification ─────────────────────────────────────────

#[test]
fn match_arms_structural_records_unify() {
    // Struct names are aliases, so arms returning `A` and `B` unify when the
    // fields line up in declaration order — same rule as if/else branches.
    assert_typecheck_snapshot!(
        r#"
        struct A {
            x: i64,
            y: bool,
        }

        struct B {
            x: i64,
            y: bool,
        }

        fn pick(c: bool, a: A, b: B) -> A {
            match c {
                true => { a },
                false => { b },
            }
        }
        "#
    );
}

#[test]
fn match_arms_record_field_order_mismatch_error() {
    // Declaration order is significant: same field set in a different order
    // is a different shape.
    assert_typecheck_snapshot!(
        r#"
        struct A {
            x: i64,
            y: bool,
        }

        struct B {
            y: bool,
            x: i64,
        }

        fn pick(c: bool, a: A, b: B) -> A {
            match c {
                true => { a },
                false => { b },
            }
        }
        "#
    );
}

#[test]
fn match_arms_structural_enums_unify() {
    assert_typecheck_snapshot!(
        r#"
        enum First {
            Go(i64),
            Stop,
        }

        enum Second {
            Go(i64),
            Stop,
        }

        fn pick(c: bool, a: First, b: Second) -> First {
            match c {
                true => { a },
                false => { b },
            }
        }
        "#
    );
}

#[test]
fn match_arms_enum_variant_order_mismatch_error() {
    // Variant order is significant — it determines the runtime tag.
    assert_typecheck_snapshot!(
        r#"
        enum First {
            Go(i64),
            Stop,
        }

        enum Second {
            Stop,
            Go(i64),
        }

        fn pick(c: bool, a: First, b: Second) -> First {
            match c {
                true => { a },
                false => { b },
            }
        }
        "#
    );
}

#[test]
fn match_arms_record_shape_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        struct A {
            x: i64,
        }

        struct B {
            x: i64,
            y: bool,
        }

        fn pick(c: bool, a: A, b: B) -> A {
            match c {
                true => { a },
                false => { b },
            }
        }
        "#
    );
}

#[test]
fn if_else_structural_records_unify() {
    assert_typecheck_snapshot!(
        r#"
        struct A {
            x: i64,
            y: bool,
        }

        struct B {
            x: i64,
            y: bool,
        }

        fn pick(c: bool, a: A, b: B) -> A {
            if (c) { a } else { b }
        }
        "#
    );
}

#[test]
fn if_else_record_field_order_mismatch_error() {
    assert_typecheck_snapshot!(
        r#"
        struct A {
            x: i64,
            y: bool,
        }

        struct B {
            y: bool,
            x: i64,
        }

        fn pick(c: bool, a: A, b: B) -> A {
            if (c) { a } else { b }
        }
        "#
    );
}

// ── trailing commas ──────────────────────────────────────────────────────────

#[test]
fn trailing_commas_everywhere() {
    assert_typecheck_snapshot!(
        r#"
        struct Point {
            x: i64,
            y: i64,
        }

        enum Shape {
            Circle(i64,),
            Rect {
                w: i64,
                h: i64,
            },
        }

        abi MyAbi {
            event Moved(x: i64, y: i64,);
            fn poke(times: i64,);
        }

        fn add(a: i64, b: i64,) -> i64 {
            let opt: Option<i64,> = Option::Some(a,);
            let p = Point { x: a, y: b, };
            match opt {
                Option::Some(v,) => { v + p.x },
                Option::None => { add(a, b,) },
            }
        }

        utxo Foo {
            main fn new() {
                yield(MyAbi,);
            }

            impl MyAbi {
                fn poke(times: i64) {}
            }
        }
        "#
    );
}

// ── integer literal radixes and ranges ───────────────────────────────────────

#[test]
fn integer_literal_radixes_infer() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let hex: u8 = 0xFF;
            let octal: i64 = 0o17;
            let binary: u16 = 0b1111000011110000;
            let inferred = 0x10 + 2;
        }
        "#
    );
}

#[test]
fn integer_literal_hex_out_of_range_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x: u8 = 0x100;
        }
        "#
    );
}

#[test]
fn negate_unsigned_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test(x: u8) -> u8 {
            -x
        }
        "#
    );
}

#[test]
fn negate_literal_inferred_unsigned_from_return_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() -> u8 {
            -1
        }
        "#
    );
}

#[test]
fn negate_literal_inferred_unsigned_from_annotation_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x: u32 = -(2 + 3);
        }
        "#
    );
}

#[test]
fn negative_literal_minimums_fit() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let a: i8 = -128;
            let b: i16 = -32768;
            let c: i32 = -2147483648;
            let d: i64 = -9223372036854775808;
            let e = -9223372036854775808;
            let f: i8 = -0x80;
        }
        "#
    );
}

#[test]
fn negative_literal_below_minimum_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x: i8 = -129;
        }
        "#
    );
}

#[test]
fn integer_literal_overflowing_i128_error() {
    // Used to panic the parser; now flows through as a range error against
    // the literal's resolved type.
    assert_typecheck_snapshot!(
        r#"
        fn test() {
            let x = 170141183460469231731687303715884105728;
        }
        "#
    );
}

#[test]
fn integer_literal_overflowing_i128_pattern_error() {
    assert_typecheck_snapshot!(
        r#"
        fn test(x: i64) -> i64 {
            match x {
                170141183460469231731687303715884105728 => { 1 },
                _ => { 0 },
            }
        }
        "#
    );
}

#[test]
fn utxo_public_method_call() {
    assert_typecheck_snapshot!(
        r#"
        utxo Foo {
            main fn new() {
                yield();
            }
            pub fn value(x: i64) -> i64 {
                x
            }
        }
        script fn example() -> i64 {
            Foo::new().value(42)
        }
        "#
    );
}

#[test]
fn utxo_public_methods_are_contract_specific() {
    assert_typecheck_snapshot!(
        r#"
        utxo Foo {
            main fn new() { yield(); }
            pub fn value() -> i64 { 1 }
        }
        utxo Bar {
            main fn new() { yield(); }
            pub fn value() -> bool { true }
        }
        script fn number() -> i64 { Foo::new().value() }
        script fn boolean() -> bool { Bar::new().value() }
        "#
    );
}

#[test]
fn utxo_private_method_access_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Foo {
            main fn new() { yield(); }
            fn hidden() {}
        }
        script fn example() {
            Foo::new().hidden();
        }
        "#
    );
}

#[test]
fn utxo_public_method_on_erased_handle_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Foo {
            main fn new() { yield(); }
            pub fn value() {}
        }
        script fn example(handle: Utxo) {
            handle.value();
        }
        "#
    );
}

#[test]
fn utxo_public_method_yield_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Foo {
            main fn new() { yield(); }
            pub fn value() { yield(); }
        }
        "#
    );
}

#[test]
fn utxo_public_method_resume_return_type_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Foo {
            main fn new() { yield(); }
            pub fn value() -> i64 { resume; }
        }
        "#
    );
}

#[test]
fn resume_inside_utxo_methods() {
    assert_typecheck_snapshot!(
        r#"
        abi Step {
            fn step();
        }

        utxo Counter {
            main fn new() {
                yield(Step);
            }

            impl Step {
                fn step() {
                    resume;
                }
            }

            pub fn advance() {
                resume;
            }

            fn helper() {
                resume;
            }
        }
        "#
    );
}

#[test]
fn resume_outside_utxo_error() {
    assert_typecheck_snapshot!(
        r#"
        fn f() {
            resume;
        }
        "#
    );
}

#[test]
fn resume_in_token_error() {
    assert_typecheck_snapshot!(
        r#"
        token MyToken {
            mint fn mint() {
                resume;
            }

            impl Token {
                fn attach(to: Utxo) {}
                fn detach(source: Utxo) {}
            }
        }
        "#
    );
}

#[test]
fn resume_in_test_error() {
    assert_typecheck_snapshot!(
        r#"
        test "resumes" {
            resume;
        }
        "#
    );
}

#[test]
fn utxo_public_method_return_type_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Foo {
            main fn new() { yield(); }
            pub fn value() -> i64 { true }
        }
        "#
    );
}

#[test]
fn utxo_public_method_argument_type_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Foo {
            main fn new() { yield(); }
            pub fn value(x: i64) {}
        }
        script fn example() {
            Foo::new().value(true);
        }
        "#
    );
}

#[test]
fn utxo_public_method_conflicts_with_public_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Foo {
            main fn new() { yield(); }
            pub fn value() {}
            pub fn value() {}
        }
        "#
    );
}

#[test]
fn utxo_public_method_conflicts_with_private_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Foo {
            main fn new() { yield(); }
            pub fn value() {}
            fn value() {}
        }
        "#
    );
}

#[test]
fn utxo_public_method_conflicts_with_main_error() {
    assert_typecheck_snapshot!(
        r#"
        utxo Foo {
            main fn new() { yield(); }
            pub fn value() {}
            main fn value() { yield(); }
        }
        "#
    );
}

#[test]
fn utxo_public_method_conflicts_with_abi_error() {
    assert_typecheck_snapshot!(
        r#"
        abi Extra { fn value(); }
        utxo Foo {
            main fn new() { yield(); }
            pub fn value() {}
            impl Extra { fn value() {} }
        }
        "#
    );
}

fn check_modules(
    files: &[(&str, &str)],
) -> Result<super::TypedModuleGraph, super::TypecheckModulesFailure> {
    let mut memory = starstream_types::MemoryFs::new();
    for (path, content) in files {
        memory.insert(path, content.as_bytes());
    }
    let mut fs = starstream_types::FileSystem::with_vfs(memory);
    let graph = crate::ModuleGraph::from_workspace(&mut fs, std::path::Path::new("/ws"))
        .expect("module graph");
    super::typecheck_modules(&graph, TypecheckOptions::default())
}

#[test]
fn module_does_not_export_prelude_items() {
    let err = check_modules(&[
        ("/ws/helper.star", "fn helper() -> i64 { 1 }\n"),
        (
            "/ws/main.star",
            indoc! {r#"
                contract;
                import { i64 as MyInt } from "./helper.star";
                script fn run() -> MyInt { 1 }
            "#},
        ),
    ])
    .expect_err("prelude type `i64` must not be exported by helper");

    assert!(
        err.errors.iter().any(|(_, e)| matches!(
            &**e,
            super::TypeErrorKind::UnknownImportFunction { name, .. } if name == "i64"
        )),
        "expected UnknownImportFunction for `i64`, got: {:?}",
        err.errors
    );

    let err = check_modules(&[
        ("/ws/helper.star", "fn helper() -> i64 { 1 }\n"),
        (
            "/ws/main.star",
            indoc! {r#"
                contract;
                import h from "./helper.star";
                script fn run() -> Option<i64> { h::Option::Some(1) }
            "#},
        ),
    ])
    .expect_err("prelude namespace `Option` must not be exported under `h::`");

    assert!(
        err.errors.iter().any(|(_, e)| matches!(
            &**e,
            super::TypeErrorKind::UnknownNamespace { name } if name == "Option"
        )),
        "expected UnknownNamespace for `Option`, got: {:?}",
        err.errors
    );
}

#[test]
fn module_does_not_reexport_imports() {
    let err = check_modules(&[
        (
            "/ws/helper.star",
            indoc! {r#"
                import { blockHeight } from starstream:std/cardano;
                fn current() -> i64 { runtime blockHeight() }
            "#},
        ),
        (
            "/ws/main.star",
            indoc! {r#"
                contract;
                import { blockHeight } from "./helper.star";
                script fn run() -> i64 { runtime blockHeight() }
            "#},
        ),
    ])
    .expect_err("WIT import `blockHeight` must not be re-exported by helper");

    assert!(
        err.errors.iter().any(|(_, e)| matches!(
            &**e,
            super::TypeErrorKind::UnknownImportFunction { name, .. } if name == "blockHeight"
        )),
        "expected UnknownImportFunction for `blockHeight`, got: {:?}",
        err.errors
    );

    let err = check_modules(&[
        ("/ws/leaf.star", "fn leaf() -> i64 { 42 }\n"),
        (
            "/ws/mid.star",
            indoc! {r#"
                import { leaf } from "./leaf.star";
                fn mid() -> i64 { leaf() }
            "#},
        ),
        (
            "/ws/main.star",
            indoc! {r#"
                contract;
                import { leaf } from "./mid.star";
                script fn run() -> i64 { leaf() }
            "#},
        ),
    ])
    .expect_err("path import `leaf` must not be re-exported by mid");

    assert!(
        err.errors.iter().any(|(_, e)| matches!(
            &**e,
            super::TypeErrorKind::UnknownImportFunction { name, .. } if name == "leaf"
        )),
        "expected UnknownImportFunction for `leaf`, got: {:?}",
        err.errors
    );
}

#[test]
fn module_exports_all_local_definition_kinds() {
    check_modules(&[
        (
            "/ws/defs.star",
            indoc! {r#"
                struct Point { x: i64 }
                enum Color { Red, Rgb(i64) }
                abi Events {
                    event Ping(x: i64);
                    effect Ask() -> i64;
                    fn tick();
                }
                utxo Counter {
                    main fn new() { yield(Events); }
                    impl Events { fn tick() {} }
                }
                token Coin {
                    storage { let mut amount: i64; }
                    mint fn create() { amount = 1; }
                    impl Token {
                        fn attach(u: Utxo) {}
                        fn detach(u: Utxo) {}
                    }
                }
                fn answer() -> i64 { 42 }
            "#},
        ),
        (
            "/ws/main.star",
            indoc! {r#"
                contract;
                import { Point, Color, Events, Ping, Ask, Counter, Coin, answer } from "./defs.star";
                import defs from "./defs.star";

                script fn run() -> i64 {
                    let p = Point { x: answer() };
                    let c1 = Color::Red;
                    let c2 = defs::Color::Rgb(p.x);
                    let u = Counter::new();
                    u.tick();
                    let t = Coin::create();
                    let holder: Utxo = u;
                    t.attach(holder);
                    emit Ping(disclose(1));
                    let _ = defs::answer();
                    match c1 {
                        Color::Red => {
                            match c2 {
                                Color::Red => { 0 },
                                Color::Rgb(v) => { v },
                            }
                        },
                        Color::Rgb(v) => { v },
                    }
                }
            "#},
        ),
    ])
    .expect("all local definition kinds should be exported");
}

#[test]
fn module_body_error_keeps_local_exports_without_leaking_prelude() {
    let err = check_modules(&[
        (
            "/ws/helper.star",
            indoc! {r#"
                fn broken() -> i64 { true }
            "#},
        ),
        (
            "/ws/main.star",
            indoc! {r#"
                contract;
                import { broken, i64 as Leaked } from "./helper.star";
                script fn run() -> Leaked { broken() }
            "#},
        ),
    ])
    .expect_err("expected helper body error and missing prelude export");

    assert!(
        !err.errors.iter().any(|(_, e)| matches!(
            &**e,
            super::TypeErrorKind::UnknownImportFunction { name, .. } if name == "broken"
        )),
        "`broken` should still be exported despite body error: {:?}",
        err.errors
    );
    assert!(
        err.errors.iter().any(|(_, e)| matches!(
            &**e,
            super::TypeErrorKind::UnknownImportFunction { name, .. } if name == "i64"
        )),
        "prelude `i64` must not be exported on body error: {:?}",
        err.errors
    );
}

#[test]
fn duplicate_namespace_import_error() {
    assert_typecheck_snapshot!(
        r#"
        import ns from starstream:std/cardano;
        import ns from starstream:std/ledger;

        fn main() -> i64 {
            runtime ns::blockHeight()
        }
        "#
    );
}

#[test]
fn namespace_import_cannot_shadow_prelude_error() {
    assert_typecheck_snapshot!(
        r#"
        import Option from starstream:std/cardano;

        fn main() -> i64 {
            runtime Option::blockHeight()
        }
        "#
    );
}

#[test]
fn enum_cannot_collide_with_namespace_import_error() {
    assert_typecheck_snapshot!(
        r#"
        import E from starstream:std/cardano;

        enum E {
            A,
        }
        "#
    );
}

#[test]
fn duplicate_path_namespace_import_error() {
    let err = check_modules(&[
        ("/ws/a.star", "fn a() -> i64 { 1 }\n"),
        ("/ws/b.star", "fn b() -> i64 { 2 }\n"),
        (
            "/ws/main.star",
            indoc! {r#"
                contract;
                import ns from "./a.star";
                import ns from "./b.star";
                script fn run() -> i64 { ns::a() + ns::b() }
            "#},
        ),
    ])
    .expect_err("duplicate namespace alias across path imports must fail");

    assert!(
        err.errors.iter().any(|(_, e)| matches!(
            &**e,
            super::TypeErrorKind::NamespaceAlreadyDefined { name } if name == "ns"
        )),
        "expected NamespaceAlreadyDefined for `ns`, got: {:?}",
        err.errors
    );
}

#[test]
fn named_enum_import_and_namespace_import_collision() {
    // Namespace import first, then named enum import with the same name.
    let err = check_modules(&[
        ("/ws/colors.star", "enum Color { Red }\n"),
        (
            "/ws/main.star",
            indoc! {r#"
                contract;
                import Color from starstream:std/cardano;
                import { Color } from "./colors.star";
                script fn run() {}
            "#},
        ),
    ])
    .expect_err("named enum import must not merge into an existing namespace import");

    assert!(
        err.errors.iter().any(|(_, e)| matches!(
            &**e,
            super::TypeErrorKind::NamespaceAlreadyDefined { name } if name == "Color"
        )),
        "expected NamespaceAlreadyDefined for `Color`, got: {:?}",
        err.errors
    );

    // Named enum import first, then namespace import with the same name.
    let err = check_modules(&[
        ("/ws/colors.star", "enum Color { Red }\n"),
        (
            "/ws/main.star",
            indoc! {r#"
                contract;
                import { Color } from "./colors.star";
                import Color from starstream:std/cardano;
                script fn run() {}
            "#},
        ),
    ])
    .expect_err("namespace import must not merge into an imported enum namespace");

    assert!(
        err.errors.iter().any(|(_, e)| matches!(
            &**e,
            super::TypeErrorKind::NamespaceAlreadyDefined { name } if name == "Color"
        )),
        "expected NamespaceAlreadyDefined for `Color`, got: {:?}",
        err.errors
    );

    // Two named enum imports with the same name still report TypeAlreadyDefined.
    let err = check_modules(&[
        ("/ws/a.star", "enum Color { Red }\n"),
        ("/ws/b.star", "enum Color { Blue }\n"),
        (
            "/ws/main.star",
            indoc! {r#"
                contract;
                import { Color } from "./a.star";
                import { Color } from "./b.star";
                script fn run() {}
            "#},
        ),
    ])
    .expect_err("duplicate named enum import must fail");

    assert!(
        err.errors.iter().any(|(_, e)| matches!(
            &**e,
            super::TypeErrorKind::TypeAlreadyDefined { name } if name == "Color"
        )),
        "expected TypeAlreadyDefined for `Color`, got: {:?}",
        err.errors
    );
}

#[test]
fn helper_import_error_does_not_panic_importers() {
    let err = check_modules(&[
        (
            "/ws/helper.star",
            indoc! {r#"
                import ns from starstream:std/cardano;
                import ns from starstream:std/ledger;
                fn add() -> i64 { 1 }
            "#},
        ),
        (
            "/ws/main.star",
            indoc! {r#"
                contract;
                import { add } from "./helper.star";
                script fn run() -> i64 { add() }
            "#},
        ),
    ])
    .expect_err("helper import error should return errors rather than panicking");

    assert!(
        err.errors.iter().any(|(_, e)| matches!(
            &**e,
            super::TypeErrorKind::NamespaceAlreadyDefined { name } if name == "ns"
        )),
        "expected NamespaceAlreadyDefined in helper, got: {:?}",
        err.errors
    );
}
