fn pick(a: bool, b: bool) -> i64 { match ((a, ()), b) { ((true, ()), _) => { 1 }, ((false, ()), true) => { 2 }, ((false, ()), false) => { 0 }, } }
