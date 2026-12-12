struct Inner { value: i64 }
fn partition() -> i64 {
    let item: Result<(i64, i64), Inner> = Result::Err(Inner { value: 2 });
    match item { Result::Ok((_, _)) => { 0 }, Result::Err(Inner { value }) => { value } }
  }

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(partition());
}
