// Function types, closures and generic functions with a type of error.
enum Late: Error {
    case minutes(Int)
    case never
}
struct Broken: Error {
    var what: String
}

func run<T, E: Error>(_ body: () throws(E) -> T) throws(E) -> T {
    return try body()
}
func late(_ n: Int) throws(Late) -> Int {
    if n > 5 {
        throw .minutes(n)
    }
    return n
}

// Nothing throws, so neither does the call.
print(run { 1 + 1 })
do {
    print(try run { () throws(Late) in try late(3) })
    print(try run { () throws(Late) -> Int in throw .minutes(9) })
} catch {
    switch error {
    case .minutes(let n): print("late by", n)
    case .never: print("never")
    }
}

// Values of such types.
let ask: (Int) throws(Late) -> Int = late
let fail: () throws(Broken) -> Void = { () throws(Broken) in throw Broken(what: "wheel") }
do {
    try fail()
} catch {
    print(error.what)
}
let any: (Int) throws -> Int = ask
do {
    print(try any(2), try any(7))
} catch {
    print(error)
}
print((try? ask(8)) ?? -1, try! ask(4))

// A closure takes the type of error that is wanted.
func twice(_ f: (Int) throws(Late) -> Int) -> [Int] {
    var got: [Int] = []
    for n in [1, 10] {
        do {
            got.append(try f(n))
        } catch .minutes(let n) {
            got.append(-n)
        } catch {
            got.append(0)
        }
    }
    return got
}
print(twice { n throws(Late) in try late(n) }, twice(late), twice { $0 * 2 })

// Errors of any type are `any Error`.
do {
    _ = try run { throw Broken(what: "axle") }
} catch let error as Broken {
    print("broken", error.what)
} catch {
    print("other")
}

// Generic code passes its type of error on.
struct Attempt<Value, Failure: Error> {
    var work: () throws(Failure) -> Value
    func map<New>(_ f: @escaping (Value) -> New) -> Attempt<New, Failure> {
        let work = self.work
        return Attempt<New, Failure> { () throws(Failure) -> New in f(try work()) }
    }
    func result() -> Result<Value, Failure> {
        do throws(Failure) {
            return .success(try work())
        } catch {
            return .failure(error)
        }
    }
}
let attempt = Attempt<Int, Late> { () throws(Late) -> Int in try late(6) }
switch attempt.map({ "\($0)" }).result() {
case .success(let s): print(s)
case .failure(.minutes(let n)): print("failed by", n)
case .failure(.never): print("never")
}
print(try Attempt<Int, Never> { 5 }.map { $0 * 2 }.result().get())

func each<T, E: Error>(_ xs: [T], _ f: (T) throws(E) -> Void) throws(E) {
    for x in xs {
        try f(x)
    }
}
each(["a", "b"]) { print($0) }
do {
    try each([1, 2, 8, 3]) { n throws(Late) in print(try late(n)) }
} catch {
    print("stopped:", error)
}
let handlers: [String: (Int) throws(Late) -> Int] = ["late": late, "same": { $0 }]
print(try handlers["same"]!(40), (try? handlers["late"]!(40)) == nil)
func outer(_ n: Int) -> String {
    func check(_ n: Int) throws(Late) {
        if n > 2 {
            throw .minutes(n)
        }
    }
    do {
        try check(n)
        return "fine"
    } catch {
        return "\(error)"
    }
}
print(outer(1), outer(3))
// As in the standard library.
func apply<T, U, E: Error>(_ x: T?, _ f: (T) throws(E) -> U) throws(E) -> U? {
    guard let x else {
        return nil
    }
    return try f(x)
}
print(apply(3) { $0 + 1 }!, apply(nil as Int?) { $0 } == nil)
do {
    print(try apply(30, late) ?? 0)
} catch {
    print("late:", error)
}
