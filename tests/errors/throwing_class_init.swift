class Box {
    let v: Int
    // expect-error: 4:5: initializers of classes cannot throw yet
    init(v: Int) throws {
        self.v = v
    }
}
