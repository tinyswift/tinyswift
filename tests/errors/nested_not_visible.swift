struct Outer {
    struct Inner {
        let x: Int
    }
}
// expect-error: 7:8: cannot find type 'Inner' in scope
let i: Inner = Outer.Inner(x: 1)
