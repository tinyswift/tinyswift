// A generic parameter `S` of the library, or of a function, is not a type
// `S` of the program, and `S.Element` not that type's `Element`.

final class Token {}

struct S {
    typealias Element = Token
    struct Index { var at = 7 }
    let token: Token
}

struct Saved: Codable, Equatable {
    var names: [String]
}

func all<S: Sequence>(_ s: S) -> [S.Element] {
    var out: [S.Element] = []
    for x in s {
        out.append(x)
    }
    return out
}

func next<S: Collection>(_ s: S, after i: S.Index) -> S.Index {
    return s.index(after: i)
}

print(all("abc"), all([1, 2]), Array("xy"))
print(next([1, 2, 3], after: 1), S.Index().at, S(token: Token()).token is Token)
print(Saved(names: ["a"]))

// Whether a value conforms is known without a box, but the value is made.
protocol Marked {}
struct Red: Marked {
    init() {
        print("red")
    }
}
enum Blue { case light, dark }
print(Red() is Marked, Blue.dark is Marked, Red() is Red)
