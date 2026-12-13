fn pick(value: (bool, bool)) -> i64 { match value { (true, _) => { 1 }, (false, _) => { 0 }, _ => { 2 }, } }
