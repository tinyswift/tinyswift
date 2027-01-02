// flags: -lc
// Going through all that is in a directory.
import Foundation

let files = FileManager.default
let root = files.temporaryDirectory.appendingPathComponent("walk-\(UUID().uuidString)", isDirectory: true)
try files.createDirectory(at: root.appendingPathComponent("a/deep"), withIntermediateDirectories: true)
try files.createDirectory(at: root.appendingPathComponent("b"), withIntermediateDirectories: true)
defer { try? files.removeItem(at: root) }
for name in ["one.txt", "a/two.txt", "a/deep/three.txt", "b/four.txt", ".hidden"] {
    try "text of \(name)".write(to: root.appendingPathComponent(name), atomically: true, encoding: .utf8)
}

var names: [String] = []
if let walk = files.enumerator(atPath: root.path) {
    for case let name as String in walk { names.append(name) }
}
print(names.sorted())

// Directories left out.
var outside: [String] = []
let walk = files.enumerator(atPath: root.path)!
while let name = walk.nextObject() as? String {
    if name == "a" { walk.skipDescendants() }
    outside.append("\(name) \(walk.level)")
}
print(outside.sorted())

// With URLs, and what they are.
var sizes: [String: Int] = [:]
var directories: [String] = []
let keys: [URLResourceKey] = [.isDirectoryKey, .fileSizeKey]
for case let url as URL in files.enumerator(at: root, includingPropertiesForKeys: keys, options: [.skipsHiddenFiles])! {
    let values = try url.resourceValues(forKeys: Set(keys))
    if values.isDirectory == true {
        directories.append(url.lastPathComponent)
    } else {
        sizes[url.lastPathComponent] = values.fileSize
    }
}
print(directories.sorted())
for (name, size) in sizes.sorted(by: { $0.key < $1.key }) { print(name, size) }
