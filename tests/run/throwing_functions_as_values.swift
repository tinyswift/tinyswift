// Array methods rethrow the errors of any function passed to them.
enum Bad: Error {
    case no(Int)
}

func check(_ n: Int) throws -> Int {
    if n > 5 { throw Bad.no(n) }
    return n * 2
}

func isSmall(_ n: Int) throws -> Bool {
    return try check(n) < 6
}

func attempt(_ xs: [Int]) {
    var seen: [Int] = []
    func local(_ n: Int) throws -> Int {
        seen.append(n)
        return try check(n)
    }
    let stored: (Int) throws -> Int = check
    do {
        print(try xs.map(check))
        print(try xs.map(local))
        print(try xs.map(stored))
        print(try xs.filter(isSmall))
        print(try xs.sorted { a, b in try check(a) < check(b) })
        var ys = xs
        try ys.sort { a, b in try check(a) > check(b) }
        print(ys)
        try ys.removeAll(where: isSmall)
        print(ys)
    } catch {
        print("caught", error, seen)
    }
    do {
        print(try xs.map(local))
    } catch {
        print("caught", error, seen)
    }
    var zs = xs
    do {
        try zs.removeAll { try check($0) == 4 }
        print(zs)
        try zs.sort { try check($0) < check($1) }
        print(zs)
    } catch {
        print("caught", error, zs)
    }
}

attempt([3, 1, 2, 5, 4])
attempt([3, 9, 1])
