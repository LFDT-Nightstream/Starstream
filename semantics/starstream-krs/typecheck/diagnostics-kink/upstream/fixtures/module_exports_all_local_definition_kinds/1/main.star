contract;
import { Point, Color, Events, Ping, Ask, Counter, Coin, answer } from "./defs.star";
import defs from "./defs.star";

script fn run() -> i64 {
    let p = Point { x: answer() };
    let c1 = Color::Red;
    let c2 = defs::Color::Rgb(p.x);
    let u = Counter::new();
    u.tick();
    let t = Coin::create();
    let holder: Utxo = u;
    t.attach(holder);
    emit Ping(disclose(1));
    let _ = defs::answer();
    match c1 {
        Color::Red => {
            match c2 {
                Color::Red => { 0 },
                Color::Rgb(v) => { v },
            }
        },
        Color::Rgb(v) => { v },
    }
}
