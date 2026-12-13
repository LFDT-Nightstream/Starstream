utxo Bindings {
    main fn new() { yield(); }

    fn continuing(pub num: i64, pub flag: bool) {
        let pub first = num;
        let pub mut second = num;
        let pub mut third: i64 = num;
        let (left, middle, right): (i64, bool, i64) = (num, flag, num);
        let mark = first + second + third + left + right;
    }

    fn terminal_mutable(num: i64) { let mut last = num; }
    fn terminal_mutable_typed(num: i64) { let mut last: i64 = num; }
    fn terminal_public(pub num: i64) { let pub last = num; }
    fn terminal_public_mutable(pub num: i64) { let pub mut last = num; }
    fn terminal_public_typed(pub num: i64) { let pub last: i64 = num; }
    fn terminal_public_mutable_typed(pub num: i64) { let pub mut last: i64 = num; }
    fn terminal_product(num: i64, flag: bool) { let (left, right) = (num, flag); }
    fn terminal_mutable_product(num: i64, flag: bool) { let mut (left, right) = (num, flag); }
    fn terminal_public_product(pub num: i64, pub flag: bool) { let pub (left, right) = (num, flag); }
    fn terminal_public_mutable_product(pub num: i64, pub flag: bool) { let pub mut (left, right) = (num, flag); }
    fn terminal_typed_product(num: i64, flag: bool) { let (left, right): (i64, bool) = (num, flag); }
}
