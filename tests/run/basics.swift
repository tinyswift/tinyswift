let a = 7
var b = 3
b += 2
print(a, b, a * b, a / b, a % b, -a % b)
print(1.5 + 2, 10.0 / 4, 0.1 + 0.2, 1e20, 1.0e-7, 100.0, -0.0)
print(Double(a) / 2, Int(9.99), Int(-9.99))
print(true && !false, 1 < 2, 2 <= 1, a == 7, a != 7)
print("x", "y", separator: "-", terminator: "!\n")
print(abs(-5), min(3, 4), max(2.5, 1), abs(-2.5))
let s = "hello"
print(s == "hello", s < "world", s)
print("unicode: \u{1F600} tab:\tend")
print("nested \("a" == "a") \((1 + 2) * 3)")
