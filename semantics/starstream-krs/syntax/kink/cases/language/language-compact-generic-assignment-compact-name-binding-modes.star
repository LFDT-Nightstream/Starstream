fn private() { let mutable: A<i64>=x; }
fn mutable() { let mut value: A<i64>=x; value; }
fn published() { let pub value: A<i64>=x; }
fn published_mutable() { let pub mut value: A<i64>=x; value; }
fn last_mutable() { let mut value: A<i64>=x; }
fn next_published() { let pub value: A<i64>=x; value; }
fn last_published_mutable() { let pub mut value: A<i64>=x; }