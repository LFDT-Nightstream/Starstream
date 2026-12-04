abi Observations { event Value(value: i64); }

fn option_case(pub subject: Option<(i64, (bool, u8))>, fallback_value: i64) -> i64 {
    let pub mut Option::Some((value, (true, 0x2a))): Option<(i64, (bool, u8))> = subject else {
        emit Value(99);
        return fallback_value;
    };
    value = value + 5;
    value
}

test "Observe" {
  emit Value(option_case(disclose(Option::Some((37, (true, 42)))), -19));
  emit Value(option_case(disclose(Option::Some((37, (false, 42)))), -19));
  emit Value(option_case(disclose(Option::Some((37, (true, 43)))), -19));
  emit Value(option_case(disclose(Option::None), -19));
}
