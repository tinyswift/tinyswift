struct P {
    var x: Int
    var y: Int
    init(x: Int) {
        self.x = x
    }
}
// expect-error: 4:5: return from initializer without initializing all stored properties
