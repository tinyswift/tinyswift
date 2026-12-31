// `exit` ends the program at once, whatever is left to do.
import Foundation

func check(_ names: [String]) -> Int {
    for name in names where name.isEmpty {
        print("no name")
        exit(EXIT_SUCCESS)
    }
    return names.count
}
defer { print("never") }
print(check(["a", "b"]))
print(check(["a", ""]))
print("never")
