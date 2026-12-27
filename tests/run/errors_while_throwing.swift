// What `defer` blocks and `deinit`s throw and catch while an error is on its
// way does not get mixed up with that error.

struct Oops: Error {
    let n: Int
}

func check(_ n: Int) throws -> Int {
    if n < 0 {
        throw Oops(n: n)
    }
    return n
}

final class Guard {
    let name = "guard"
    deinit {
        do {
            print("deinit", try check(1))
        } catch {
            print("deinit failed")
        }
    }
}

func work(_ n: Int) throws {
    defer {
        do {
            print("defer", try check(2))
            _ = try check(-2)
            print("not here")
        } catch {
            print("defer caught", error)
        }
    }
    let g = Guard()
    _ = try check(n)
    print("worked", g.name)
}

for n in [1, -1] {
    do {
        try work(n)
    } catch {
        print("caught", error)
    }
}
do {
    let g = Guard()
    throw Oops(n: -5)
} catch {
    print("caught", error)
}
