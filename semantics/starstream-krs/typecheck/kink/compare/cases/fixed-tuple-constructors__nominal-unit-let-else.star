struct Leaf { value: i64 }
enum State { Missing, Ready(i64) }
enum Choice { Wrap((State, bool)), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap((State::Missing, _)) = input else { return -1; };
    17
}
