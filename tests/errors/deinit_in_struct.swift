struct S {
    deinit {}
}
// expect-error: 2:5: deinitializers may only be declared within a class
