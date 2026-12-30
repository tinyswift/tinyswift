import Foundation

struct Plain {
    let x: Int
}
// expect-error: 7:13: instance method 'encode' requires that 'Plain' conform to 'Encodable'
let d = try JSONEncoder().encode(Plain(x: 1))
