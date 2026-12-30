// A number in an `AnyHashable` is the same in any number type.
let numbers: Set<AnyHashable> = [AnyHashable(1010 as UInt16), AnyHashable(2020), AnyHashable(3030.0), AnyHashable(0.5)]
print(numbers.contains(UInt32(1010)), numbers.contains(Int(1010)), numbers.contains(Float(1010)), numbers.contains("1010"))
print(numbers.contains(UInt16(3030)), numbers.contains(Int8(30)), numbers.contains(3030.0 as Float), numbers.contains(0.5 as Float))
print(AnyHashable(UInt64.max) == AnyHashable(-1), AnyHashable(1) == AnyHashable(true), AnyHashable(2) == AnyHashable(2.0))
var names: [AnyHashable: String] = [1: "one", "1": "text"]
names[1.0] = "uno"
print(names.count, names[1 as UInt8]!, names["1"]!, AnyHashable(1 as UInt8).base is UInt8)

// `Float` hashes, too.
let floats: Set<Float> = [1.5, 2.5, 1.5, 0.0, -0.0]
print(floats.count, floats.contains(2.5), floats.contains(3))
struct P: Hashable { var a: Float; var b: Float? }
print([P(a: 1, b: nil): 1][P(a: 1, b: nil)]!)
