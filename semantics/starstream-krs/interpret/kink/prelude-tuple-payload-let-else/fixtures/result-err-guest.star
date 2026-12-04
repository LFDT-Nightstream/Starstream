abi Observations { event Value(value: i64); }

fn result_err(subject: Result<u8, (i64, bool)>) -> i64 {
    let Result::Err((value, true)) = subject else {
        return -17;
    };
    value
}

test "Observe" {
  emit Value(result_err(Result::Err((42, true))));
  emit Value(result_err(Result::Err((42, false))));
  emit Value(result_err(Result::Ok(3)));
}
