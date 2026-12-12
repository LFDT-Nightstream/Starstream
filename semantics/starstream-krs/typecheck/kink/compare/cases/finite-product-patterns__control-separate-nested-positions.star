fn pick(value: ((bool, bool), (bool, bool))) -> i64 { match value { ((true, _), (false, _)) => { 1 }, _ => { 0 }, } }
