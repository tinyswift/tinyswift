struct S {
    deinit {}
}
// expect-error: 2:5: deinitializer cannot be declared in struct 'S' that conforms to 'Copyable'
