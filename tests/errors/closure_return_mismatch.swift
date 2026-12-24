let pick = { (n: Int) in
    if n > 0 {
        return 1
    }
    // expect-error: 6:12: cannot convert value of type 'String' to specified type 'Int'
    return "none"
}
print(pick(1))
