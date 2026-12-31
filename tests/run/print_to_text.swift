// `print(to:)` in a program that names nothing else of its kind.
var log = ""
print("a", 1, to: &log)
print("b", 2, separator: "-", terminator: "!", to: &log)
print(log)
