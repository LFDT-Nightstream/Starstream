struct Inner { value: i64 }

fn produce(input: Inner) -> Inner { input }

fn choose(input: Inner) -> i64 { produce(input).value }
