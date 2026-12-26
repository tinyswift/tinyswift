// `guard` at the top level declares global variables, which functions see.
class Box {
    let n: Int
    init(_ n: Int) {
        self.n = n
    }
    deinit {
        print("deinit", n)
    }
}

enum Shape {
    case named(String, Box)
    case empty
}

func make(_ n: Int) -> Box? {
    return Box(n)
}

guard let box = make(1), box.n == 1 else {
    fatalError("no box")
}
guard case .named(let name, let inner) = Shape.named("a\(box.n)", Box(2)) else {
    fatalError("not named")
}

func show() {
    print(box.n, name, inner.n)
}

show()
