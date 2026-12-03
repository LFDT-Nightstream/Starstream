fn main(pub initial: Result<i8, bool>) -> Result<i8, bool> {
    let pub mut value = initial;
    value = disclose(Result::Ok(1));
    value
}
