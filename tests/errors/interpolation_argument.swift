// expect-error: 5:17: cannot convert value of type 'String' to specified type 'Int'
extension String.StringInterpolation {
    mutating func appendInterpolation(hex v: Int) { appendLiteral(String(v, radix: 16)) }
}
print("v \(hex: "a")")
