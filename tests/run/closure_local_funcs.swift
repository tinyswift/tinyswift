let run = {
    func greet(_ name: String) -> String {
        func shout(_ s: String) -> String { s.uppercased() }
        return "hello, " + shout(name)
    }
    print(greet("tinyswift"))
    let inner = {
        func twice(_ n: Int) -> Int { n * 2 }
        print(twice(21))
    }
    inner()
}
run()
