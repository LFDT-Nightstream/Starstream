contract;
import { child } from "./raiser.star";
import { Get, Log } from "./effects.star";

script fn run(seed: i64) {
    let value: i64 = seed + 1;
    try {
        emit Log(child(100, 200));
    } with Get() {
        value + seed
    }
}
