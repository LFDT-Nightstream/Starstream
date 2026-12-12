struct Inner { value: i64 }
fn partition() -> i64 { match Result::Err(Inner { value: 2 }) {
    Result::Ok((one, true)) => { one + 1 },
    Result::Ok((_, false)) => { 0 },
    Result::Err(Inner { value }) => { value },
  } }
