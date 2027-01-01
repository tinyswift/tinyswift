// flags: -lc
// `FileManager`, `FileHandle`, and data and texts at URLs.
import Foundation

let fm = FileManager.default
let root = fm.temporaryDirectory.appendingPathComponent("tinyswift-files-\(UInt32.random(in: 0...UInt32.max))")
try fm.createDirectory(at: root, withIntermediateDirectories: true)
defer { try? fm.removeItem(at: root) }

// Texts and bytes, also such that are not UTF-8.
let note = root.appendingPathComponent("note.txt")
try "first\nsecond\n".write(to: note, atomically: true, encoding: .utf8)
print(try String(contentsOf: note, encoding: .utf8).split(separator: "\n"))
let raw = root.appendingPathComponent("raw.bin")
try Data([0xFF, 0, 0x41, 0xC3]).write(to: raw, options: .atomic)
print(Array(try Data(contentsOf: raw)))
print(fm.contents(atPath: raw.path)?.count ?? -1, fm.contents(atPath: root.path + "/none") == nil)
print(fm.createFile(atPath: root.path + "/empty", contents: nil))

// Values as JSON.
struct Settings: Codable, Equatable {
    var name: String
    var sizes: [Int]
}
let settings = Settings(name: "small", sizes: [1, 2])
let file = root.appendingPathComponent("settings.json")
try JSONEncoder().encode(settings).write(to: file)
print(try JSONDecoder().decode(Settings.self, from: Data(contentsOf: file)) == settings)

// Directories.
let deep = root.appendingPathComponent("a/b/c")
try fm.createDirectory(atPath: deep.path, withIntermediateDirectories: true)
try fm.createDirectory(atPath: deep.path, withIntermediateDirectories: true)
do {
    try fm.createDirectory(atPath: root.path + "/x/y", withIntermediateDirectories: false)
} catch {
    print("no directory x")
}
print(try fm.contentsOfDirectory(atPath: root.path).sorted())
print(try fm.subpathsOfDirectory(atPath: root.path + "/a").sorted())
let found = try fm.contentsOfDirectory(at: root, includingPropertiesForKeys: nil, options: .skipsHiddenFiles)
print(found.map(\.lastPathComponent).sorted().filter { $0.hasSuffix("json") })
var isDirectory: ObjCBool = false
print(fm.fileExists(atPath: deep.path, isDirectory: &isDirectory), isDirectory.boolValue)
print(fm.fileExists(atPath: note.path, isDirectory: &isDirectory), isDirectory.boolValue)
print(fm.fileExists(atPath: root.path + "/none"), fm.isReadableFile(atPath: note.path))
let attributes = try fm.attributesOfItem(atPath: note.path)
print(attributes[.size] as? Int ?? -1, attributes[.type] as? FileAttributeType == .typeRegular)

// Copying, moving and removing.
try fm.copyItem(atPath: note.path, toPath: deep.path + "/copy.txt")
try fm.copyItem(at: root.appendingPathComponent("a"), to: root.appendingPathComponent("a2"))
print(fm.contentsEqual(atPath: root.path + "/a", andPath: root.path + "/a2"))
try fm.moveItem(at: note, to: root.appendingPathComponent("moved.txt"))
print(fm.fileExists(atPath: note.path), fm.fileExists(atPath: root.path + "/moved.txt"))
do {
    try fm.moveItem(atPath: root.path + "/moved.txt", toPath: raw.path)
} catch {
    print("raw.bin is there")
}
try fm.removeItem(atPath: root.path + "/a")
print(fm.fileExists(atPath: deep.path))
do {
    try fm.removeItem(atPath: root.path + "/a")
} catch {
    print("already removed")
}

// An open file.
let log = root.path + "/log"
_ = fm.createFile(atPath: log, contents: Data("one\n".utf8))
if let h = FileHandle(forWritingAtPath: log) {
    _ = h.seekToEndOfFile()
    h.write(Data("two\n".utf8))
    try h.write(contentsOf: Data("three\n".utf8))
    try h.close()
}
let h = try FileHandle(forReadingFrom: URL(fileURLWithPath: log))
print(String(decoding: h.readData(ofLength: 4), as: UTF8.self), terminator: "")
print(try h.offset())
print(String(decoding: try h.readToEnd() ?? Data(), as: UTF8.self), terminator: "")
print(try h.readToEnd() == nil)
try h.seek(toOffset: 4)
print(try h.read(upToCount: 3).map { String(decoding: $0, as: UTF8.self) } ?? "nothing")
h.closeFile()
print(FileHandle(forReadingAtPath: root.path + "/none") == nil)
