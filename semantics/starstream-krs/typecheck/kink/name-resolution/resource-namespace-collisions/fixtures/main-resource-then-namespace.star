contract;

import { Counter as Port } from "./resource.star";
import Port from "./functions.star";

script fn run() -> i64 { Port::ping() }
