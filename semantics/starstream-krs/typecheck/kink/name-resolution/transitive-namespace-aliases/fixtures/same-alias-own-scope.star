contract;
import Mid from "./mid.star";
import Hidden from "./leaf.star";
script fn run() -> i64 { Mid::mid() + Hidden::leaf() }
