struct Inner { value: i64 }
fn partition() -> i64 { match Result::Err(Inner { value: 2 }) {
    Result::Ok((true, two)) => { 1 + two },
    Result::Ok((false, _)) => { 0 },
    Result::Err(Inner { value }) => { value },
  } }
