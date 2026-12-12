enum Outer { Wrap(Option<(bool, i64)>), Empty }
abi Observations { event Value(value: i64); }

fn choose(choice: Outer) -> i64 {
    match choice {
        Outer::Wrap(Option::Some((true, n))) => { n },
        Outer::Wrap(Option::Some((false, n))) => { n + 1 },
        Outer::Wrap(Option::None) => { 4 },
        Outer::Empty => { 7 },
    }
}

test "Observe" {
    emit Value(choose(Outer::Wrap(Option::Some((true, 61)))));
    emit Value(choose(Outer::Wrap(Option::Some((false, 61)))));
    emit Value(choose(Outer::Wrap(Option::None)));
    emit Value(choose(Outer::Empty));
}
