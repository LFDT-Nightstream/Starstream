enum Choice { Pick {}, Missing } fn f(choice: Choice) -> i64 { let Choice::Pick {} = choice else { return 0; }; 1 }
