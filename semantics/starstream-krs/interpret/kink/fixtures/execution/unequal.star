script fn example() -> bool {
    !(false != false)
        && (false != true)
        && (true != false)
        && !(!false != !false)
}
