fn pick(value: (bool, bool)) -> i64 { match value { (true, second) => { if (second) { 4 } else { 2 } }, (false, _) => { 0 }, } }
