// Labeled statements.

outer: for i in 1...5 {
    for j in 1...5 {
        if j > i { continue outer }
        if i * j > 8 { break outer }
        print(i, j, terminator: "; ")
    }
}
print()

var n = 0
search: while true {
    n += 1
    switch n % 7 {
    case 0:
        break search
    case 3:
        continue search
    default:
        break
    }
    print(n, terminator: " ")
}
print("found", n)

var count = 0
loop: repeat {
    count += 1
    if count % 2 == 0 { continue loop }
    if count > 7 { break loop }
    print(count, terminator: " ")
} while count < 100
print()

func firstPair(_ target: Int) -> (Int, Int) {
    var result = (0, 0)
    rows: for a in 0..<10 {
        for b in 0..<10 where false {
            print(b)
        }
        for b in a..<10 {
            if a * b == target {
                result = (a, b)
                break rows
            }
        }
    }
    return result
}
print(firstPair(24), firstPair(81), firstPair(97))

func classify(_ x: Int) -> String {
    var s = "?"
    check: if x > 0 {
        if x > 100 {
            s = "big"
            break check
        }
        s = "positive"
    } else {
        s = "non-positive"
    }
    return s
}
print(classify(5), classify(500), classify(-1))

func loopForever() -> Int {
    var i = 0
    spin: while true {
        i += 1
        while true {
            if i > 3 { return i }
            continue spin
        }
    }
}
print(loopForever())
