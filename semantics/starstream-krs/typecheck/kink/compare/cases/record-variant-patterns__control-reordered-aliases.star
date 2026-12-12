enum Message { Empty, Pair { count: i64, selected: bool } }
script fn pick(value: Message) -> i64 { match value { Message::Empty => { 0 }, Message::Pair { selected: flag, count: amount } => { if (flag) { amount } else { 0 } }, } }
