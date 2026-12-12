enum Message {
    Ping,
    Pong(i64),
}

fn respond(msg: Message) -> i64 {
    match msg {
        Message::Ping => {
            0
        },
        Message::Pong(value) => {
            value
        },
    }
}
