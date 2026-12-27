// expect-error: 9:1: cannot use mutating member on immutable value: 'name' is a 'let' constant
extension String {
    mutating func shout() {
        self = uppercased()
    }
}

let name = "a"
name.shout()
