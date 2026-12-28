// The message is only computed if the condition is false.
func describe(_ x: Int) -> String {
    print("describing \(x)")
    return "x is \(x)"
}
let small = [1, 2]
for i in 0..<3 {
    precondition(i < 3, "no item \(small[i + 10])")
}
precondition(small.count == 2, describe(2))
let x = 41
print("before")
if x == 40 {
    fatalError("not \(x)")
}
precondition(x == 42, describe(x))
// expect-trap: Precondition failed: x is 41
