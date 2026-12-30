protocol P {}
class B: P<Int> {}
// expect-error: 2:7: cannot inherit from protocol type with generic argument 'P'
