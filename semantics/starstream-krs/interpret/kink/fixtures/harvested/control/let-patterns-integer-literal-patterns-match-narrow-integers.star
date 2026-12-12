
script fn u8_hit() -> i64 {
    let x: u8 = 200;
    match x {
        200 => {
            1
        },
        _ => {
            0
        },
    }
}

script fn u8_miss() -> i64 {
    let x: u8 = 7;
    match x {
        200 => {
            1
        },
        _ => {
            0
        },
    }
}

script fn u32_above_i32_max() -> i64 {
    let x: u32 = 4000000000;
    match x {
        4000000000 => {
            1
        },
        _ => {
            0
        },
    }
}

script fn u8_let_else() -> i64 {
    let x: u8 = 5;
    let 5 = x else { return 0; };
    1
}
