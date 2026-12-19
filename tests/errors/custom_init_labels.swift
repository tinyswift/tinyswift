struct P {
    var x: Int
    init(value: Int) {
        x = value
    }
}
let p = P(x: 1)
// expect-error: 7:9: no 'P' initializer accepts the argument labels '(x:)'
