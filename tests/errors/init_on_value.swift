class Base {
    init() {}
}

print(Base().init())
// expect-error: 5:14: 'init' is a member of the type; use 'type(of: ...)' to initialize a new object of the same dynamic type
