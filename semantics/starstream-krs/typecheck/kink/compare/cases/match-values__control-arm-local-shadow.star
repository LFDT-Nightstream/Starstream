fn read(value: Option<i64>) -> i64 { let result = match value { Option::Some(n) => { let n = 7; n }, Option::None => { 0 }, }; result + 1 }
