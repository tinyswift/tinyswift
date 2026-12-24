// `Result<Success, Failure>`: a value or an error, as a value.

enum ParseError: Error {
    case empty
    case tooLong(Int)
}

struct Wrapped: Error {
    let inner: ParseError
}

func parse(_ s: String) -> Result<Int, ParseError> {
    if s.isEmpty {
        return .failure(.empty)
    }
    if s.count > 5 {
        return .failure(.tooLong(s.count))
    }
    return .success(s.count)
}

func show(_ r: Result<Int, ParseError>) -> String {
    switch r {
    case .success(let n):
        return "ok \(n)"
    case .failure(let e):
        return "error \(e)"
    }
}

print(show(parse("abc")), show(parse("")), show(parse("abcdefg")))
print(show(parse("ab").map { $0 * 10 }))
let checked = parse("abcd").flatMap { n in n % 2 == 0 ? Result<Int, ParseError>.success(n / 2) : .failure(.empty) }
print(show(checked))
let wrapped = parse("").mapError { Wrapped(inner: $0) }
switch wrapped {
case .success:
    print("no")
case .failure(let w):
    print("wrapped", w.inner)
}
do {
    let n = try parse("xyz").get()
    print("got", n)
    _ = try parse("").get()
} catch {
    print("caught", error)
}
let anyError: Result<String, any Error> = .success("fine")
print(try anyError.get())

// In a `throws(E)` function, `throw .case` names a case of `E`.
func strict(_ s: String) throws(ParseError) -> Int {
    if s.isEmpty {
        throw .empty
    }
    return s.count
}

do {
    print(try strict("four"))
    _ = try strict("")
} catch {
    print("strict", error)
}
