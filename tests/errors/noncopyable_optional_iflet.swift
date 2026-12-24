// expect-error: 7:16: 'o' is borrowed and cannot be consumed
struct Token: ~Copyable {
    let id: Int
}

func f(_ o: borrowing Token?) {
    if let t = o { print(t.id) }
}
