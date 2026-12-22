func describe(_ x: Int) -> String {
    return "Int \(x)"
}
func describe(_ x: Double) -> String {
    return "Double \(x)"
}
func describe(_ x: String) -> String {
    return "String \(x)"
}
func describe(_ x: [Int]) -> String {
    return "array of \(x.count)"
}
func describe(_ x: UInt8) -> String {
    return "byte \(x)"
}
func describe(_ x: Int?) -> String {
    return "optional \(x ?? 0)"
}
let b: UInt8 = 7
let maybe: Int? = 3
print(describe(1), describe(2.5), describe("s"), describe([1, 2]), describe(b))
print(describe(maybe), describe(Int(b) + 1), describe(Double(4)))
let f: (Double) -> String = describe
print(f(1.5))
func send(_ v: UInt8) {
    print("byte", v)
}
func send(_ v: Int) {
    print("int", v)
}
send(b)
send(300)
struct Uart {
    var sent: [String] = []
    mutating func send(_ v: UInt8) {
        sent.append("byte \(v)")
    }
    mutating func send(_ v: String) {
        for b in v.utf8 {
            send(b)
        }
    }
    mutating func send(_ v: Int) {
        send(String(v))
    }
    static func make(_ n: Int) -> Uart {
        var u = Uart()
        u.send(n)
        return u
    }
    static func make(_ s: String) -> Uart {
        var u = Uart()
        u.send(s)
        return u
    }
}
var u = Uart()
let byte: UInt8 = 65
u.send(byte)
u.send("hi")
u.send(42)
print(u.sent)
print(Uart.make(7).sent, Uart.make("x").sent)
protocol Sink {
    func put(_ x: Int) -> String
}
struct S: Sink {
    func put(_ x: String) -> String {
        return "sink:" + x
    }
    func put(_ x: Int) -> String {
        return "i:\(x)"
    }
}
let sink: any Sink = S()
print(sink.put(3), S().put("a"), S().put(4))
func show<T: Sink>(_ v: T) -> String {
    return v.put(9)
}
print(show(S()))
struct Box<T> {
    var v: T
    func tag(_ x: Int) -> String {
        return "int \(x)"
    }
    func tag(_ x: Bool) -> String {
        return "bool \(x)"
    }
}
let bx = Box(v: 1)
print(bx.tag(1), bx.tag(true))
