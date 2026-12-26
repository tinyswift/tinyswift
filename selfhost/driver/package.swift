// Packages: a directory with a `tinyswift.toml` manifest and its sources
// under `Sources/`, built as one module. Ported from src/package.rs, but
// for dependencies.
import Foundation

let manifestName = "tinyswift.toml"

struct Manifest {
    var name = ""
    // C libraries to link with.
    var link: [String] = []
    var hasDependencies = false
}

// A string value, `"..."` without quotes or backslashes inside, or nil.
func stringValue(_ text: String) -> String? {
    if text.count < 2 || !text.hasPrefix("\"") || !text.hasSuffix("\"") {
        return nil
    }
    let inner = String(text.dropFirst().dropLast())
    return inner.contains("\"") || inner.contains("\\") ? nil : inner
}

// An array of strings, `["a", "b"]`, or nil.
func stringArray(_ text: String) -> [String]? {
    if !text.hasPrefix("[") || !text.hasSuffix("]") {
        return nil
    }
    var out: [String] = []
    for part in String(text.dropFirst().dropLast()).split(separator: ",") {
        let item = part.trimmingCharacters(in: .whitespaces)
        if item.isEmpty {
            continue
        }
        guard let s = stringValue(item) else {
            return nil
        }
        out.append(s)
    }
    return out
}

// Drops a `#` comment, unless the `#` is inside a string.
func withoutComment(_ line: String) -> String {
    var inString = false
    var out = ""
    for ch in line {
        if ch == "\"" {
            inString = !inString
        }
        if ch == "#" && !inString {
            break
        }
        out.append(ch)
    }
    return out.trimmingCharacters(in: .whitespaces)
}

func isASCIIWord(_ ch: Character) -> Bool {
    return (ch >= "a" && ch <= "z") || (ch >= "A" && ch <= "Z") || (ch >= "0" && ch <= "9") || ch == "_" || ch == "-"
}

func isValidName(_ name: String) -> Bool {
    return !name.isEmpty && name.allSatisfy { isASCIIWord($0) }
}

func parseManifest(_ text: String) throws -> Manifest {
    var m = Manifest()
    var section = ""
    var number = 0
    func at(_ message: String) -> UsageError {
        return UsageError(message: "\(manifestName):\(number): \(message)")
    }
    for raw in text.split(separator: "\n", omittingEmptySubsequences: false) {
        number += 1
        let line = withoutComment(String(raw))
        if line.isEmpty {
            continue
        }
        if line.hasPrefix("[") {
            if !line.hasSuffix("]") {
                throw at("expected ']'")
            }
            section = String(line.dropFirst().dropLast()).trimmingCharacters(in: .whitespaces)
            if section != "package" && section != "dependencies" && section != "registries" {
                throw at("unknown section '[\(section)]'")
            }
            continue
        }
        guard let equals = line.firstIndex(of: "=") else {
            throw at("expected 'key = \"value\"'")
        }
        let key = String(line[line.startIndex..<equals]).trimmingCharacters(in: .whitespaces)
        let value = String(line[line.index(after: equals)...]).trimmingCharacters(in: .whitespaces)
        if section == "dependencies" {
            m.hasDependencies = true
        } else if section == "registries" {
            continue
        } else if section.isEmpty {
            throw at("'\(key)' must be in the [package] section")
        } else if key == "link" {
            guard let libs = stringArray(value) else {
                throw at("the value of 'link' must be an array of strings, like [\"ssl\"]")
            }
            for l in libs {
                let valid = l.allSatisfy { $0.isLetter || $0.isNumber || "_-.+".contains($0) }
                if l.isEmpty || l.hasPrefix("-") || !valid {
                    throw at("invalid library name '\(l)'")
                }
            }
            m.link = libs
        } else {
            guard let v = stringValue(value) else {
                throw at("the value of '\(key)' must be a string")
            }
            if key == "name" {
                m.name = v
            } else if key != "version" {
                throw at("unknown key '\(key)'")
            }
        }
    }
    if m.name.isEmpty {
        throw UsageError(message: "\(manifestName): missing 'name' in [package]")
    }
    if !isValidName(m.name) {
        throw UsageError(
            message: "\(manifestName): invalid package name '\(m.name)' (use letters, digits, '_' and '-')")
    }
    return m
}

// The `.swift` files under `dir`, in order, without hidden directories.
func swiftFiles(_ dir: String) throws -> [String] {
    guard let names = directory(dir) else {
        throw UsageError(message: "cannot read '\(dir)'")
    }
    var out: [String] = []
    for n in names {
        let path = joinPath(dir, n)
        if isDirectory(path) {
            if !n.hasPrefix(".") {
                out += try swiftFiles(path)
            }
        } else if n.hasSuffix(".swift") {
            out.append(path)
        }
    }
    return out.sorted()
}

// Makes the package in `dir` what `o` compiles.
func usePackage(_ dir: String, _ o: inout Options) throws {
    let path = joinPath(dir, manifestName)
    if !FileManager.default.fileExists(atPath: path) {
        // The message comes with the usage text.
        throw NotPorted(what: "no input files")
    }
    guard let text = try? String(contentsOfFile: path, encoding: .utf8) else {
        throw UsageError(message: "cannot read '\(path)'")
    }
    let m = try parseManifest(text)
    if m.hasDependencies {
        throw NotPorted(what: "dependencies")
    }
    let sources = try swiftFiles(joinPath(dir, "Sources"))
    if sources.isEmpty {
        throw UsageError(message: "no Swift files in '\(joinPath(dir, "Sources"))'")
    }
    o.inputs = sources.filter { fileName($0) == "main.swift" } + sources.filter { fileName($0) != "main.swift" }
    let tests = joinPath(dir, "Tests")
    if o.command == "test" && isDirectory(tests) {
        o.inputs += try swiftFiles(tests)
    }
    let build = joinPath(dir, ".build")
    if !makeDirectory(build) {
        throw UsageError(message: "cannot create '\(build)'")
    }
    o.module = m.name.replacing("-", with: "_")
    o.stem = joinPath(build, m.name)
    for l in m.link where !o.link.contains("-l" + l) {
        o.link.append("-l" + l)
    }
}

// Creates a package named like the directory `dir`, which must not exist
// yet or be empty.
func createPackage(_ dir: String) throws -> String {
    let name = fileName(dir)
    _ = try parseManifest("[package]\nname = \"\(name)\"\n")
    if let names = directory(dir), !names.isEmpty {
        throw UsageError(message: "'\(dir)' already exists and is not empty")
    }
    let module = name.replacing("-", with: "_")
    let files = [
        (manifestName, "[package]\nname = \"\(name)\"\nversion = \"0.1.0\"\n"),
        ("Sources/main.swift", "print(greeting(for: \"world\"))\n"),
        (
            "Sources/greeting.swift",
            "func greeting(for name: String) -> String {\n    return \"Hello, \\(name)!\"\n}\n"
        ),
        (
            "Tests/greeting_tests.swift",
            "import Testing\n@testable import \(module)\n\n@Test func greetsByName() {\n    #expect(greeting(for: \"Ann\") == \"Hello, Ann!\")\n}\n"
        ),
        (".gitignore", "/.build\n"),
    ]
    for (file, text) in files {
        let path = joinPath(dir, file)
        if !makeDirectory(parentPath(path) ?? ".") || !writeFile(path, text) {
            throw UsageError(message: "cannot write '\(path)'")
        }
    }
    return "Created package '\(name)' in \(dir)"
}
