fn pick(value: (bool, bool)) -> i64 { match value { (true, _) => { 1 }, (_, true) => { 2 }, (false, false) => { 0 }, } }
