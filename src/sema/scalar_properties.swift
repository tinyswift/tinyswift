// What Unicode says of a character: `scalar.properties`.
extension Unicode.Scalar {
    var properties: __ScalarProperties {
        return __ScalarProperties(__character: Character(self), __value: value)
    }
}

enum __ScalarNumericType: Hashable, Sendable {
    case decimal, digit, numeric
}

struct __ScalarProperties: Sendable {
    let __character: Character
    let __value: UInt32

    var isAlphabetic: Bool { return __character.isLetter }
    var isWhitespace: Bool { return __character.isWhitespace }
    var isUppercase: Bool { return __character.isUppercase }
    var isLowercase: Bool { return __character.isLowercase }
    var isCased: Bool { return __character.isCased }
    var isASCIIHexDigit: Bool { return __character.isASCII && __character.isHexDigit }
    var lowercaseMapping: String { return __Text_lowercased(String(__character)) }
    var uppercaseMapping: String { return __Text_uppercased(String(__character)) }
    var numericType: __ScalarNumericType? {
        if !__character.isNumber {
            return nil
        }
        // (The digits in circles and the small ones are not decimal.)
        let small = __value >= 0x2070 && __value <= 0x2089 || __value == 0xB2 || __value == 0xB3 || __value == 0xB9
        return __character.wholeNumberValue == nil ? .numeric : small ? .digit : .decimal
    }
    var numericValue: Double? {
        if __value >= 0xBC && __value <= 0xBE {
            return Double(__value - 0xBB) / 4
        }
        return __character.wholeNumberValue.map { Double($0) }
    }
}
