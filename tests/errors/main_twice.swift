@main struct A { static func main() {} }
@main struct B { static func main() {} }
// expect-error: 2:1: 'main' attribute can only apply to one type in a module
