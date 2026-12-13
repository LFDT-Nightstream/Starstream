//! A while frame keeps the test and continuation across one body evaluation.

use super::{DestinationKind, Step};
use crate::guest::Guest;
use crate::image::{EvaluatedValue, Expression, Instruction};

k::rules! {
    for Guest;
    use DestinationKind::{SelectPreparedWhile, SelectWhile};
    use EvaluatedValue::Value;
    use Instruction::{RepeatWhile, While};
    use Step::{Evaluate, Execute, NextPreparedWhile, NextWhile, Resolve, Returned, Trapped};
    use Instruction::{CheckPreparedWhile, RestorePreparedWhile, RestoreWhile, WhilePrepared};

    restore_while_frame: {
        k: [Execute(receiver, RestoreWhile(suffix, condition, body, next), activation), ..],
    } => { k: [Execute(receiver, suffix, activation), NextWhile(condition, body, next), ..] };
    restore_prepared_while_frame: {
        k: [Execute(receiver, RestorePreparedWhile(suffix, test, slot, body, next), activation), ..],
    } => { k: [Execute(receiver, suffix, activation), NextPreparedWhile(test, slot, body, next), ..] };

    evaluate_prepared_test: {
        k: [Execute(receiver, WhilePrepared(test, slot, body, next), activation), ..],
    } => { k: [Execute(receiver, test, activation), NextPreparedWhile(test, slot, body, next), ..] };

    read_prepared_test: {
        k: [Execute(receiver, CheckPreparedWhile(), activation), frame @ NextPreparedWhile(_, slot, _, _), ..],
    } => { k: [Resolve(receiver, Expression::Local(slot), SelectPreparedWhile(), activation), frame, ..] };
    continue_after_prepared_test: {
        k: [Evaluate(receiver, Value(true), SelectPreparedWhile(), activation), frame @ NextPreparedWhile(_, _, body, _), ..],
    } => { k: [Execute(receiver, body, activation), frame, ..] };
    exit_after_prepared_test: {
        k: [Evaluate(receiver, Value(false), SelectPreparedWhile(), activation), NextPreparedWhile(_, _, _, next), ..],
    } => { k: [Execute(receiver, next, activation), ..] };
    repeat_prepared_while: {
        k: [Execute(receiver, RepeatWhile(), activation), frame @ NextPreparedWhile(test, _, _, _), ..],
    } => { k: [Execute(receiver, test, activation), frame, ..] };
    return_from_prepared_while: {
        k: [Returned(receiver, ty, value), NextPreparedWhile(_, _, _, _), ..],
    } => { k: [Returned(receiver, ty, value), ..] };
    unwind_prepared_while: {
        k: [Trapped(), NextPreparedWhile(_, _, _, _), ..],
    } => { k: [Trapped(), ..] };
    evaluate_while_test: {
        k: [Execute(receiver, While(condition, body, next), activation), ..],
    } => { k: [Resolve(receiver, condition, SelectWhile(condition, body, next), activation), ..] };
    execute_while_body: {
        k: [Evaluate(receiver, Value(true), SelectWhile(condition, body, next), activation), ..],
    } => { k: [Execute(receiver, body, activation), NextWhile(condition, body, next), ..] };
    leave_while: {
        k: [Evaluate(receiver, Value(false), SelectWhile(_, _, next), activation), ..],
    } => { k: [Execute(receiver, next, activation), ..] };
    repeat_while: {
        k: [Execute(receiver, RepeatWhile(), activation), NextWhile(condition, body, next), ..],
    } => { k: [Execute(receiver, While(condition, body, next), activation), ..] };
    return_from_while: {
        k: [Returned(receiver, ty, value), NextWhile(_, _, _), ..],
    } => { k: [Returned(receiver, ty, value), ..] };
    unwind_while: {
        k: [Trapped(), NextWhile(_, _, _), ..],
    } => { k: [Trapped(), ..] };
}
