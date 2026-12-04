import Provider from "./provider.star";

fn choose(input: Result<(Option<bool>, bool), Provider::Inner>) -> i64 {
    match Provider::identity(input) {
        Result::Ok((Option::Some(_), _)) => { 1 },
        Result::Ok((Option::None, _)) => { 2 },
        Result::Err(Provider::Inner { value }) => { value },
    }
}

abi Observations { event Value(value: i64); }
test "Observe" {
    emit Value(choose(Result::Ok((Option::Some(true), false))));
    emit Value(choose(Result::Ok((Option::None, true))));
    emit Value(choose(Result::Err(Provider::Inner { value: 37 })));
}
