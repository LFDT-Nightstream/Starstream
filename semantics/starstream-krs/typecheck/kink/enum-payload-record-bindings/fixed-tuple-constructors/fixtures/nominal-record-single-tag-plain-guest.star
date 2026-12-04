struct Leaf { value: i64 }
enum State { Ready { value: i64 } }
enum Choice { Wrap((State, bool)) }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap((State::Ready { value }, _)) = input;
    value
}

abi Observations { event Value(value: i64); }
test "Observe" { emit Value(choose(Choice::Wrap((State::Ready { value: 37 }, false)))); }
