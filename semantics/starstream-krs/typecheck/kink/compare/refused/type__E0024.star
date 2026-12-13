enum Item { Value(i64) }
fn f(item: Item) { match item { Item::Value(_, _) => {}, _ => {} } }
