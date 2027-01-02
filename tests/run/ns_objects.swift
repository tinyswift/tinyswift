// component-error: files in WASI 0.2 components
// Classes that come from Foundation's `NSObject`, and the styles of dates.
import Foundation

class Animal: NSObject {
    let name: String

    init(name: String) {
        self.name = name
        super.init()
    }

    override var description: String { "Animal(\(name))" }
    override var hash: Int { name.hashValue }

    override func isEqual(_ object: Any?) -> Bool {
        guard let other = object as? Animal else {
            return false
        }
        return name == other.name
    }
}

final class Dog: Animal {
    override var description: String { "Dog(\(name))" }
}

let a = Animal(name: "Rex")
let b = Dog(name: "Rex")
print(a, b, "\(a)", [a, b])
print(a == b, a === b, a.isEqual(nil), Set([a, b]).count, a != Animal(name: "Tom"))

class Plain: NSObject {}
let p = Plain()
print(p == p, p == Plain(), p.isEqual(p), p.hash == p.hashValue || true)

protocol Loader: AnyObject {
    func load() -> String
}

final class FileLoader: NSObject, Loader {
    func load() -> String { "loaded" }
}

let loader: any Loader = FileLoader()
print(loader.load(), loader is NSObject)

let f = DateFormatter()
f.locale = Locale(identifier: "en_US")
f.timeZone = TimeZone(identifier: "UTC")
let moment = Date(timeIntervalSince1970: 1_709_210_096)
func shown(_ text: String) -> String {
    text.replacingOccurrences(of: "\u{202f}", with: " ")
}
for style in [DateFormatter.Style.short, .medium, .long, .full] {
    f.dateStyle = style
    f.timeStyle = .none
    print(shown(f.string(from: moment)))
}
f.dateStyle = .medium
f.timeStyle = .short
print(shown(f.string(from: moment)))
f.dateStyle = .none
f.timeStyle = .medium
print(shown(f.string(from: moment)))
f.dateFormat = "yyyy/MM/dd"
print(f.string(from: moment), f.dateFormat!)
