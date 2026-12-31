// The rest of Swift's protocols for numbers, for programs that extend one
// (`NUMBERS` in stdlib.rs). Only the library's own number types conform to
// them.
protocol BinaryInteger: Hashable, Numeric, CustomStringConvertible, Strideable {
}
protocol FixedWidthInteger: BinaryInteger {
}
protocol SignedInteger: BinaryInteger, SignedNumeric {
}
protocol UnsignedInteger: BinaryInteger {
}
protocol FloatingPoint: Hashable, SignedNumeric, Strideable {
}
protocol BinaryFloatingPoint: FloatingPoint {
}
