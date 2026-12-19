// flags: --no-alloc
// expect-error: 10:11: wrapping a value in an 'any' type allocates memory
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
}
func use(_ p: any P) -> Int { p.f() }
print(use(A()))
