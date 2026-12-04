contract;
import { before, after } from "./helper.star";
script fn run() -> i64 { before() + after() + unresolved }
