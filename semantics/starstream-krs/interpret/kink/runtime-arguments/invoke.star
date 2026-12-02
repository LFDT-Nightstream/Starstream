import { combine as compute, readValue as read } from example:fixture/host;

script fn run() -> i64 {
    runtime compute(runtime read(), true, runtime read(), 9007199254740993)
}
