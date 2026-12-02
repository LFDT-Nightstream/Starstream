contract;
import { Reading } from "./readings.star";
import readings from "./readings.star";

script fn run() -> i64 {
    let reading = readings::Reading::Sample(9, false, 4);
    match reading {
        Reading::Empty => { 0 },
        Reading::Sample(first, _, last,) => { first - last },
    }
}
