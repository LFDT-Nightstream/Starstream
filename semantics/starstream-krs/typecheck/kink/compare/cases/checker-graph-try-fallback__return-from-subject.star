abi Hooks {
    effect Read(value: i64);
}

script fn unwrap_or_return(result: Result<i64, i64>) -> i64 {
    let Result::Ok(value) = result else {
        try {
            raise Read(0);
            return 0;
        } with Read(_) {}
    };
    value
}
