contract;
import { Point as Position, answer } from "./defs.star";

script fn run() -> i64 {
    let point: Position = Position { x: answer() };
    point.x
}
