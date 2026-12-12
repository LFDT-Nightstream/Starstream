struct Inner { value: i64 }
fn partition() -> i64 { match Result::Err(Inner { value: 2 }) {
    Result::Ok((one, two)) => { one + two },
    Result::Err(Inner { value }) => { value },
  } }
