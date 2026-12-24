// expect-error: 7:13: missing reinitialization of inout parameter 'o' after consume
struct Token: ~Copyable {
    let id: Int
}

func f(_ o: inout Token?) -> Token? {
    let t = o
    if t == nil { return nil }
    o = nil
    return t
}
