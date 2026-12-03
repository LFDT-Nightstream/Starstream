contract;
import { Kept } from "./helper.star";
script fn run() -> i64 { let kept = Kept { x: 1 }; kept.x }
