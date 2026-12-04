contract;

import { Counter as Port } from "./resource.star";
import Helpers from "./functions.star";

script fn run() -> i64 { Port::open().value() + Helpers::ping() }
