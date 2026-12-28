// expect-error: 9:9: property 'self.name' not initialized at super.init call
class Animal {
    init() { describe() }
    func describe() { print("animal") }
}
class Dog: Animal {
    let name: String
    override init() {
        super.init()
        name = "Rex"
    }
    override func describe() { print(name) }
}
print(Dog().name)
