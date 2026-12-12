abi Observations { event Value(value: i64); }

fn direct_some() -> i64 {
    let Option::Some((value, true)) = Option::Some((43, true)) else {
        return -16;
    };
    value
}

test "Observe" {
  emit Value(direct_some());
}
