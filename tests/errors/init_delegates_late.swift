// expect-error: 6:9: 'self' used before 'self.init' call or assignment to 'self'
struct S {
    var a: Int
    init(x: Int) { a = x }
    init() {
        a = 2
        self.init(x: 1)
    }
}
print(S().a)
