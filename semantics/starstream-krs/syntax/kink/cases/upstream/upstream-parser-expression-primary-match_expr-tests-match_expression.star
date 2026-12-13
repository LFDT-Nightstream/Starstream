script fn upstream_fixture() {
match value {
    Result::Ok(inner) => {
        inner
    },
    Result::Err(reason) => {
        reason
    },
}

}
