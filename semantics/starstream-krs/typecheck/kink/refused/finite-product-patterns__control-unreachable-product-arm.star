fn pick(value: (bool, bool)) -> i64 { match value { (true, _) => { 1 }, (true, false) => { 2 }, (false, _) => { 0 }, } }
