let f: (Int) -> Int = { x in
    print(x)
    print(x + 1)
}
// expect-error: 4:1: missing return in closure expected to return 'Int'
