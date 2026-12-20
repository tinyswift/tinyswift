// component-error: files in WASI 0.2 components
// Files through the part of Foundation tinyswift provides.
import Foundation

let path = "tinyswift-files-test.txt"
print(FileManager.default.fileExists(atPath: path))
do {
    try "first line\nsecond: héllo\n".write(toFile: path, atomically: true, encoding: .utf8)
    print(FileManager.default.fileExists(atPath: path))
    let text = try String(contentsOfFile: path, encoding: .utf8)
    print(text.count, text.split(separator: "\n").count)
    print(text, terminator: "")
    try FileManager.default.removeItem(atPath: path)
    print(FileManager.default.fileExists(atPath: path))
} catch {
    print("unexpected error")
}
do {
    _ = try String(contentsOfFile: "no/such/file.txt", encoding: .utf8)
    print("read a missing file")
} catch {
    print("missing file throws")
}
do {
    try FileManager.default.removeItem(atPath: path)
    print("removed twice")
} catch {
    print("removing a missing file throws")
}
