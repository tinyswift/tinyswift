// expect-error: 15:11: 't' used after consume
struct Token: ~Copyable {
    let id: Int
}

struct Box<T: ~Copyable>: ~Copyable {
    var value: T
}

extension Box: Copyable where T: Copyable {}

func f() {
    let t = Box(value: Token(id: 1))
    let u = t
    print(t.value.id, u.value.id)
}
