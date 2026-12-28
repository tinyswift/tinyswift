// expect-error: 6:31: variable 'self.a' used before being initialized
struct S {
    var a: Int
    init() {
        for i in 0..<3 {
            if i == 1 { print(a) }
            a = i
        }
        a = 1
    }
}
print(S().a)
