import Foundation

struct Plain {
    let x: Int
}
// expect-error: 7:34: type 'Plain' does not conform to protocol 'Codable'
let d = try JSONEncoder().encode(Plain(x: 1))
