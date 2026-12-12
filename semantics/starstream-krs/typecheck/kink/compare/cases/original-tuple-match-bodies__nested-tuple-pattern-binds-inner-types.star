fn test(value: ((i64, bool), i64) ) -> i64 {
    match value {
        ((n, flag), m) => {
            if (flag) {
                n
            } else {
                m
            }
        },
    }
}
