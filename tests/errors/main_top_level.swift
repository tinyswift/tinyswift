@main struct A { static func main() {} }
print("x")
// expect-error: 1:1: 'main' attribute cannot be used in a module that contains top-level code
