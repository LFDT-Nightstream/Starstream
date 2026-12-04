abi Observations { event Value(value: i64); }

fn result_ok(subject: Result<(i64, bool), u8>) -> i64 {
    let Result::Ok((value, true)) = subject else {
        return -18;
    };
    value
}

test "Observe" {
  emit Value(result_ok(Result::Ok((41, true))));
  emit Value(result_ok(Result::Ok((41, false))));
  emit Value(result_ok(Result::Err(3)));
}
