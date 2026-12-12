enum Outer { Wrap(Result<(bool, i64), (bool, i64)>), Empty }
abi Observations { event Value(value: i64); }
fn choose(choice: Outer) -> i64 {
  match choice {
    Outer::Wrap(Result::Ok((true, n))) => { n },
    Outer::Wrap(Result::Ok((false, n))) => { n + 1 },
    Outer::Wrap(Result::Err((true, n))) => { n + 2 },
    Outer::Wrap(Result::Err((false, n))) => { n + 3 },
    Outer::Empty => { 7 },
  }
}
test "Observe" {
    emit Value(choose(Outer::Wrap(Result::Ok((true, 10)))));
    emit Value(choose(Outer::Wrap(Result::Ok((false, 10)))));
    emit Value(choose(Outer::Wrap(Result::Err((true, 10)))));
    emit Value(choose(Outer::Wrap(Result::Err((false, 10)))));
    emit Value(choose(Outer::Empty));
}
