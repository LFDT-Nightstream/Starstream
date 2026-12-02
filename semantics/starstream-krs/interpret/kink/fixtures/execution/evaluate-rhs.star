script fn example() -> bool {
    false || (true && (if (true) { error } else { false }))
}
