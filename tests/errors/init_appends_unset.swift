// expect-error: 5:9: variable 'self.a' used before being initialized
struct S {
    var a: [Int]
    init() {
        a.append(1)
        a = [2]
    }
}
print(S().a)
