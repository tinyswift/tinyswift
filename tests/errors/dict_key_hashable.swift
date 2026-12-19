struct P {
    var x: Int
}
let d: [P: Int] = [:]
// expect-error: 4:9: type 'P' does not conform to protocol 'Hashable'
