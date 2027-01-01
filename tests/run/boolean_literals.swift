// Types that are written as `true` and `false`, in comparisons.
struct Flag: Equatable, ExpressibleByBooleanLiteral, ExpressibleByStringLiteral { var s: String
    init(booleanLiteral b: Bool) { s = "\(b)" }; init(stringLiteral b: String) { s = b } }
let j: Flag = true; let o: Flag? = j; let none: Flag? = nil
print(j == true, true == j, o == true, o != false, true == o, none == true, o == "true", j == "false")
let flags: [Flag] = [true, false, "maybe"]
print(flags.firstIndex(of: false)!, flags.first == true, flags.last != true, flags == [true, false, "maybe"])
let b: Bool? = true
print(b == true, true == b, b != false, b ?? false == true)
