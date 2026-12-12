script fn example() -> bool {
    (true || (if (true) { error } else { false })) && !(false && (if (true) { error } else { false }))
}
