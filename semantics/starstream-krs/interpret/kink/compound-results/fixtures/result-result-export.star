script fn result_value(is_ok: bool) -> Result<i64, bool> {
    if (is_ok) {
        Result::Ok(42)
    } else {
        Result::Err(false)
    }
}
