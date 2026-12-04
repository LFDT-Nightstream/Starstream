contract;

import { Counter as Port, later } from "./resource.star";
import Port from "./functions.star";

script fn run(value: Port) -> i64 { Port::ping(); later(); missing() }
