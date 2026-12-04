enum Single { Only(i64) }
struct Wrapper { single: Single, flag: bool }
enum Choice { Item(Wrapper) }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Wrapper { single: Single::Only(value), flag }) = input;
    if (flag) { value } else { -19 }
}
