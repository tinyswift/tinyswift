// expect-error: 5:16: value of type 'UInt8' has no member 'squared'
extension Int {
    var squared: Int { return self * self }
}
print(UInt8(3).squared)
