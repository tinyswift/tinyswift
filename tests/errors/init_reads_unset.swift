// expect-error: 5:20: variable 'self.s' used before being initialized
class C {
    var s: String
    init() {
        print(self.s.count)
        s = "x"
    }
}
_ = C()
