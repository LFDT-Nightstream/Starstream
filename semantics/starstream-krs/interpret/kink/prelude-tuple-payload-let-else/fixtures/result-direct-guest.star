abi Observations { event Value(value: i64); }

fn direct_err() -> i64 {
    let Result::Err((value, true)): Result<u8, (i64, bool)> = Result::Err((44, true)) else {
        return -15;
    };
    value
}

test "Observe" {
  emit Value(direct_err());
}
