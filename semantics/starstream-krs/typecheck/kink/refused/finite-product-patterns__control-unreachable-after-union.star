fn pick(value: (bool, bool)) -> i64 { match value { (true, true) => { 1 }, (true, false) => { 2 }, (true, _) => { 3 }, (false, _) => { 0 }, } }
