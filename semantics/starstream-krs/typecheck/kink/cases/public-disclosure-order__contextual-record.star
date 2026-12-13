struct Payload { number: i8, flag: bool }

fn main(pub initial: Payload) -> Payload {
    let pub mut value = initial;
    value = Payload { number: 1, flag: true };
    value
}
