import { TokenReleased as Release } from starstream:effects/std;

script fn release(t: Token) {
    raise Release(t);
}
