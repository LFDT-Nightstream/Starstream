contract;
import Mid from "./mid.star";
import Leaf from "./leaf.star";
script fn run() -> i64 { Leaf::leaf() + Mid::mid() }
