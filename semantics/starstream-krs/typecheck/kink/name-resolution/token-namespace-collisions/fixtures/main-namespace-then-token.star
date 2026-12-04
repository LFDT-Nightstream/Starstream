contract;

import Port from "./functions.star";
import { Counter as Port } from "./resource.star";

script fn run() -> i64 { Port::ping() }
