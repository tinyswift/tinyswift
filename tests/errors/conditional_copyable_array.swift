// expect-error: 12:13: type 'Box<Token>' does not conform to protocol 'Copyable'
struct Token: ~Copyable {
    let id: Int
}

struct Box<T: ~Copyable>: ~Copyable {
    var value: T
}

extension Box: Copyable where T: Copyable {}

let boxes = [Box(value: Token(id: 1))]
