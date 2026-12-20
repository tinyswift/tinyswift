struct Plain {
    let x: Int
}
// expect-error: 5:8: type 'Plain' does not conform to protocol 'Encodable'
struct Box: Codable {
    let p: Plain
}
