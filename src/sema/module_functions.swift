// What `Swift.max(a, b)` calls where the program has a `max` of its own.
func __tsSwift_max<T: Comparable>(_ a: T, _ b: T) -> T { return b >= a ? b : a }
func __tsSwift_max<T: Comparable>(_ a: T, _ b: T, _ c: T) -> T {
    return __tsSwift_max(__tsSwift_max(a, b), c)
}
func __tsSwift_min<T: Comparable>(_ a: T, _ b: T) -> T { return b < a ? b : a }
func __tsSwift_min<T: Comparable>(_ a: T, _ b: T, _ c: T) -> T {
    return __tsSwift_min(__tsSwift_min(a, b), c)
}
func __tsSwift_abs<T: SignedNumeric & Comparable>(_ x: T) -> T { return x < 0 ? -x : x }
func __tsPrintTexts(_ items: [String], separator: String = " ", terminator: String = "\n") {
    print(items.joined(separator: separator) + terminator, terminator: "")
}
func __tsSwift_zip<A, B>(_ a: [A], _ b: [B]) -> [(A, B)] {
    var all: [(A, B)] = []
    var i = 0
    while i < a.count && i < b.count {
        all.append((a[i], b[i]))
        i += 1
    }
    return all
}
func __tsSwift_swap<T>(_ a: inout T, _ b: inout T) {
    let had = a
    a = b
    b = had
}
