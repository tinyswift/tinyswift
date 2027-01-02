// A closure after a call is for a parameter that takes a function, not for
// an `@autoclosure` one before it that has a default value.
enum Oops: Error, Equatable {
    case small, large
}

func fails<T>(
    _ work: @autoclosure () throws -> T, _ message: @autoclosure () -> String = "no message", _ check: (any Error) -> Void = { _ in }
) {
    do {
        _ = try work()
        print("worked:", message())
    } catch {
        check(error)
    }
}

func read(_ n: Int) throws -> Int {
    if n > 10 {
        throw n > 100 ? Oops.large : Oops.small
    }
    return n
}

func same<T: Equatable>(_ a: @autoclosure () throws -> T, _ b: @autoclosure () throws -> T, _ note: @autoclosure () -> String = "") {
    do {
        print(try a() == b(), note())
    } catch {
        print("caught", error)
    }
}

fails(try read(11)) { same($0 as? Oops, .small) }
fails(try read(101), "too large") { same($0 as? Oops, .small, "a note") }
fails(try read(12)) { error in print("failed with", error) }
fails(try read(1)) { print($0) }
fails(try read(2), "two")
