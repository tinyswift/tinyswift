// flags: -lc
// Text from units that may not be valid, and values that change places.

let bytes: [UInt8] = [104, 105]
print(String(validating: bytes, as: UTF8.self) ?? "none")
print(String(validating: [0xff, 104] as [UInt8], as: UTF8.self) == nil)
print(String(validating: [0x68, 0xd83d, 0xde00] as [UInt16], as: UTF16.self) ?? "none")
print(String(validating: [0x68, 0xd800] as [UInt16], as: UTF16.self) == nil)
print(String(validating: [0x1f600, 0x41] as [UInt32], as: UTF32.self) ?? "none")
print(String(validating: [0x110000] as [UInt32], as: UTF32.self) == nil)
print(String(validating: [104, -1] as [Int8], as: UTF8.self) == nil)

struct Token: ~Copyable {
    var number: Int

    deinit {
        print("used", number)
    }
}

func trade() {
    var a = Token(number: 1)
    var b = Token(number: 2)
    swap(&a, &b)
    print(a.number, b.number)
    let old = exchange(&a, with: Token(number: 3))
    print(old.number, a.number)
}

trade()
var list = [1, 2]
let before = exchange(&list, with: [])
print(before, list)
