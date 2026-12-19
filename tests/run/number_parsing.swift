// Parsing numbers from strings: nil unless all of it is a number that fits.
let doubles = ["1.5", "-0.25", "1e3", ".5", "5.", "abc", "", "1e", "+7", "0.1",
               "3.141592653589793", "2.5e-3", "1.7976931348623157e308", "1.7976931348623159e308",
               "2.2250738585072014e-308", "4.9406564584124654e-324", "1e-400", "9007199254740993",
               "9007199254740993.0000000000000000000000001", "123456789012345678901234567890e-10"]
for x in doubles {
    let d: Double? = Double(x)
    print(x, d ?? -99.0)
}
let ints = ["9223372036854775807", "-9223372036854775808", "9223372036854775808", "+3", "-", "007", "1_0", " 1"]
for y in ints {
    let i: Int? = Int(y)
    let u: UInt64? = UInt64(y)
    let b: Int8? = Int8(y)
    let w: UInt16? = UInt16(y)
    print(y, i ?? 0, u ?? 0, b ?? 0, w ?? 0)
}
let f: Float? = Float("0.1")
print(f ?? 0)
let chars: [Character] = ["\n", "\r\n", "\t", "ß", "Σ", "中", "€", "¿", "9"]
for c in chars {
    print(c.isNewline, c.isWhitespace, c.isLetter, c.isNumber, c.isUppercase, c.isLowercase,
          c.isPunctuation, c.isASCII, c.asciiValue ?? 0, c.wholeNumberValue ?? -1)
}
