enum OptionView { None, Some((bool, i64)) }
enum Outer { Wrap(OptionView), Empty }
abi Observations { event Value(value: i64); }

fn choose(choice: Outer) -> i64 {
    match choice {
        Outer::Wrap(Option::Some((true, n))) => { n },
        Outer::Wrap(Option::Some((false, n))) => { n + 1 },
        Outer::Wrap(Option::None) => { 4 },
        Outer::Empty => { 7 },
    }
}

