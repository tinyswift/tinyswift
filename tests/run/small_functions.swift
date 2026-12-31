// Functions of the standard library for text in C, closures and bits.
func run(_ f: () -> Int) -> Int {
    withoutActuallyEscaping(f) { g in
        let kept: [() -> Int] = [g]
        return kept[0]()
    }
}
print(run { 4 })
let s = "héllo"
print(s.firstIndex(of: "l")!.utf16Offset(in: s))
s.withCString { p in print(p[0], p[1]) }
let c: CChar = 65
print(c, CChar.max)
print(unsafeBitCast(Float(1), to: UInt32.self))
print(_isDebugAssertConfiguration())
let at = String.Index(utf16Offset: 3, in: s)
print(s[at], s[..<at])
func f(_ b: Bool) -> Void? { if b { return () }; return nil }
print(f(true) == nil, f(false) == nil)
let g: (Int) -> Void? = { x in guard x > 1 else { return nil }; return () }
print(g(1) == nil, g(2) == nil)
func h() { return () }
h()
let r: Result<Void, Never> = .success(())
print(r)
enum Pair { case one((Int, Int)), two(Int, Int), none(Void) }
print(Pair.one((1, 2)), Pair.two(1, 2), Pair.none(()))
