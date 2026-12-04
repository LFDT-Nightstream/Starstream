contract;

import { MyToken } from "./token.star";

script fn burn_provider(token: MyToken) -> u64 {
    token.my_burn()
}
