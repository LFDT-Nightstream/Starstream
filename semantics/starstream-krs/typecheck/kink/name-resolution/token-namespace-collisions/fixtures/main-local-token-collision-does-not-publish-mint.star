contract;

import { Counter as Kept } from "./resource.star";

script fn run() -> i64 { Kept::open(); 7 }
