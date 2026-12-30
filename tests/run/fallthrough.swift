// `fallthrough`: the statements of the next case come after this one's.
func steps(_ n: Int) -> [String] {
    var out: [String] = []
    switch n {
    case 1:
        out.append("one")
        fallthrough
    case 2:
        out.append("two")
        if out.count > 1 {
            out.append("both")
            fallthrough
        }
        out.append("alone")
    case 3, 4:
        let words = ["three", "four"].map { $0 + "!" }
        out += words
        fallthrough
    default:
        out.append("end")
    }
    return out
}
for i in 1...5 { print(steps(i)) }

enum Level { case low, middle(Int), high }
func rank(_ l: Level) -> Int {
    switch l {
    case .low:
        fallthrough
    case .middle(_):
        return 1
    case .high:
        return 2
    }
}
print(rank(.low), rank(.middle(3)), rank(.high))

func name(_ n: Int) -> String {
    let s =
        switch n {
    case 0: fallthrough
    case 1: "small"
    default: "large"
    }
    return s
}
print(name(0), name(1), name(2))

for i in 0..<3 {
    switch i {
    case 0:
        do {
            guard i > 0 else { fallthrough }
            print("never")
        }
    case 1:
        print("0 or 1:", i)
        continue
    default:
        break
    }
    print("after", i)
}

enum Shape { case square(Int), rect(Int, Int), dot }
func area(_ s: Shape) -> Int {
    var extra = 0
    switch s {
    case .square(let w):
        extra = 100
        fallthrough
    case .rect(let w, _):
        return extra + w
    case .dot:
        let w = 5
        extra += w
    }
    return extra
}
print(area(.square(3)), area(.rect(4, 5)), area(.dot))
