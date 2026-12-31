// expect-error: 3:5: 'unowned' may only be applied to class types, not 'Int'
struct S {
    unowned let x: Int
}
