// `try` in the conditions of cases and of `repeat`, and `return nil` from
// inside a `do` with `catch` clauses.

enum Failure: Error {
    case negative, noNumber
}

func isBig(_ n: Int) throws -> Bool {
    if n < 0 {
        throw Failure.negative
    }
    return n > 10
}

func size(_ n: Int?) throws -> String {
    switch n {
    case let x? where try isBig(x):
        return "big \(x)"
    case 5?:
        return "five"
    case let x? where try !isBig(x) && x > 3:
        return "middle"
    case nil:
        return "none"
    default:
        return "small"
    }
}

for n in [20, 5, 7, 1, nil, -1] {
    do {
        print(try size(n))
    } catch {
        print(error)
    }
}

func sizes(_ xs: [Int]) throws -> [String] {
    var out: [String] = []
    for x in xs {
        switch x {
        case let y where try isBig(y):
            if y == 11 {
                break
            }
            out.append("B\(y)")
        case 3:
            break
        case _ where x == 4:
            out.append("four")
        default:
            out.append("small")
        }
    }
    return out
}
print(try sizes([1, 11, 3, 4, 40]))

func firstBig() throws -> Int {
    var i = 7
    repeat {
        i += 1
        if i == 50 {
            break
        }
    } while try !isBig(i)
    return i
}
print(try firstBig())

let word: String =
    switch 12 {
case let y where (try? isBig(y)) == true: "yes"
default: "no"
}
print(word)

func number(_ s: String) throws -> Int {
    guard let n = Int(s) else {
        throw Failure.noNumber
    }
    return n
}

struct Even {
    let n: Int
    init?(never: Bool) { nil }
    init?(_ text: String) {
        do {
            guard !text.isEmpty else {
                return nil
            }
            n = try number(text)
        } catch {
            print("not", text, error)
            return nil
        }
        if n % 2 != 0 {
            return nil
        }
    }
    init?(strict text: String) throws {
        do {
            if text == "?" {
                return nil
            }
            n = try isBig(number(text)) ? 1 : 2
        } catch Failure.negative {
            n = 0
        }
    }
}

final class Holder {
    let n: Int
    init?(_ text: String) {
        do {
            if text == "" {
                return nil
            }
            n = try number(text)
        } catch {
            return nil
        }
    }
}

print(Even(never: true) == nil, Even("") == nil, Even("12")!.n, Even("x") == nil, Even("3") == nil)
print(try Even(strict: "?") == nil, try Even(strict: "-2")!.n, try Even(strict: "20")!.n)
do {
    _ = try Even(strict: "x")
} catch {
    print(error)
}
print(Holder("") == nil, Holder("5")!.n, Holder("q") === nil)
