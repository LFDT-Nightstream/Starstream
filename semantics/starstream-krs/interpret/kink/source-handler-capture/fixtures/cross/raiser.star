contract;
import { Get } from "./effects.star";

script fn child(value: i64, spare: i64) -> i64 {
    raise Get()
}
