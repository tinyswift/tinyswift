// expect-error: 6:9: a non-failable initializer cannot delegate to failable initializer 'init(rawValue:)' written with 'init?'
enum Direction: String {
    case north, south

    init(text: String) {
        self.init(rawValue: text)
    }
}

print(Direction(text: "north"))
