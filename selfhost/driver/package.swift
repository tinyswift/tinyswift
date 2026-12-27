// Packages: a directory with a `tinyswift.toml` manifest and its sources
// under `Sources/`, built as one module, and the packages it needs (see
// dependencies.swift). Ported from src/package.rs.
import Foundation

let manifestName = "tinyswift.toml"

struct Manifest {
    var name = ""
    var version = "0.1.0"
    // C libraries to link with.
    var link: [String] = []
    var dependencies: [Dependency] = []
    // `[registries]`: names and locations.
    var registries: [String: String] = [:]
}

// An entry of `[dependencies]`.
struct Dependency {
    let name: String
    let source: DependencySource
    // The versions it may have, if the manifest says so.
    let version: VersionRequirement?
}

enum DependencySource {
    // Relative to the package that declares it.
    case path(String)
    case git(String, GitRevision)
    // One of the names in `[registries]`, or the default registry.
    case registry(String?)
}

enum GitRevision {
    // The repository's default branch.
    case latest
    case commit(String)
    case tag(String)
    case branch(String)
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

// The lines of `text`, which may end as on Windows.
func textLines(_ text: String) -> [String] {
    var lines = text.replacing("\r\n", with: "\n").split(separator: "\n", omittingEmptySubsequences: false).map { String($0) }
    if lines.last == "" {
        lines.removeLast()
    }
    return lines
}

// `key = value`, without the spaces around them, or nil.
func keyValue(_ line: String) -> (key: String, value: String)? {
    guard let equals = line.firstIndex(of: "=") else {
        return nil
    }
    let key = String(line[line.startIndex..<equals]).trimmingCharacters(in: .whitespaces)
    let value = String(line[line.index(after: equals)...]).trimmingCharacters(in: .whitespaces)
    return (key: key, value: value)
}

// An inline table of strings, `{ key = "value", ... }`, or nil.
func inlineTable(_ text: String) -> [(String, String)]? {
    if text.count < 2 || !text.hasPrefix("{") || !text.hasSuffix("}") {
        return nil
    }
    var rest = String(text.dropFirst().dropLast()).trimmingCharacters(in: .whitespaces)
    var out: [(String, String)] = []
    while !rest.isEmpty {
        guard let field = keyValue(rest), field.value.hasPrefix("\"") else {
            return nil
        }
        let chars = Array(field.value)
        var end = 1
        while end < chars.count && chars[end] != "\"" {
            end += 1
        }
        if end == chars.count {
            return nil
        }
        out.append((field.key, String(chars[1..<end])))
        rest = String(chars[(end + 1)...]).trimmingCharacters(in: .whitespaces)
        if rest.hasPrefix(",") {
            rest = String(rest.dropFirst()).trimmingCharacters(in: .whitespaces)
        }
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

// What can be the name of a package in a registry.
func isPackageName(_ name: String) -> Bool {
    guard let first = name.first else {
        return false
    }
    return isASCIIWord(first) && first.isLetter && name.count <= 64 && isValidName(name)
}

// An entry of `[dependencies]`: a version, or a table that says where the
// package comes from.
func parseDependency(_ name: String, _ value: String) throws -> Dependency {
    let needs = UsageError(
        message: "dependency '\(name)' needs a source: a version, { path = \"...\" } or { git = \"...\" }")
    var fields: [String: String] = [:]
    if let v = stringValue(value) {
        fields["version"] = v
    } else {
        guard let table = inlineTable(value) else {
            throw needs
        }
        for (key, v) in table {
            if !["path", "git", "rev", "tag", "branch", "version", "registry"].contains(key) {
                throw UsageError(message: "unknown key '\(key)' in dependency '\(name)'")
            }
            if fields[key] == nil {
                fields[key] = v
            }
        }
    }
    var version: VersionRequirement? = nil
    if let v = fields["version"] {
        version = parseRequirement(v)
        if version == nil {
            throw UsageError(
                message: "invalid version '\(v)' in dependency '\(name)' (use \"1.2\" or \">=1.2, <1.5\")")
        }
    }
    let revisions = ["rev", "tag", "branch"].filter { fields[$0] != nil }
    let places = ["path", "git", "registry"].filter { fields[$0] != nil }
    if places.count > 1 {
        throw needs
    }
    if let p = fields["path"], revisions.isEmpty {
        return Dependency(name: name, source: .path(p), version: version)
    }
    if let url = fields["git"] {
        if version != nil {
            throw UsageError(message: "dependency '\(name)' is from git: use rev, tag or branch, not version")
        }
        if revisions.count > 1 {
            throw UsageError(message: "dependency '\(name)' may have only one of rev, tag and branch")
        }
        var revision = GitRevision.latest
        if let r = fields["rev"] {
            revision = .commit(r)
        } else if let t = fields["tag"] {
            revision = .tag(t)
        } else if let b = fields["branch"] {
            revision = .branch(b)
        }
        return Dependency(name: name, source: .git(url, revision), version: nil)
    }
    if fields["path"] != nil || version == nil || !revisions.isEmpty {
        throw needs
    }
    if !isPackageName(name) {
        throw UsageError(message: "'\(name)' cannot be the name of a package in a registry")
    }
    return Dependency(name: name, source: .registry(fields["registry"]), version: version)
}

func parseManifest(_ text: String) throws -> Manifest {
    var m = Manifest()
    var section = ""
    var number = 0
    func at(_ message: String) -> UsageError {
        return UsageError(message: "\(manifestName):\(number): \(message)")
    }
    for raw in textLines(text) {
        number += 1
        let line = withoutComment(raw)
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
        guard let field = keyValue(line) else {
            throw at("expected 'key = \"value\"'")
        }
        let (key, value) = (field.key, field.value)
        if section == "dependencies" {
            if !isValidName(key) {
                throw at("invalid dependency name '\(key)'")
            }
            if m.dependencies.contains(where: { $0.name == key }) {
                throw at("duplicate dependency '\(key)'")
            }
            do {
                m.dependencies.append(try parseDependency(key, value))
            } catch let e as UsageError {
                throw at(e.message)
            }
        } else if section == "registries" {
            guard let location = stringValue(value), !location.isEmpty else {
                throw at("the registry '\(key)' must be a string: a URL or a directory")
            }
            if !isValidName(key) || m.registries[key] != nil {
                throw at("invalid or duplicate registry name '\(key)'")
            }
            m.registries[key] = location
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
            } else if key == "version" {
                m.version = v
            } else {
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

// A package found on disk.
struct Package {
    let root: String
    let manifest: Manifest
    // `main.swift` first, then the rest in path order.
    let sources: [String]
    let tests: [String]

    // The Swift module name.
    var module: String {
        return manifest.name.replacing("-", with: "_")
    }

    // Where build products go.
    var buildDirectory: String {
        return joinPath(root, ".build")
    }
}

// The package whose manifest is in `dir`.
func loadPackage(_ dir: String) throws -> Package {
    let path = joinPath(dir, manifestName)
    let manifest = try parseManifest(try readText(path))
    let sources = try swiftFiles(joinPath(dir, "Sources"))
    if sources.isEmpty {
        throw UsageError(message: "no Swift files in '\(joinPath(dir, "Sources"))'")
    }
    let tests = joinPath(dir, "Tests")
    return Package(
        root: dir, manifest: manifest,
        sources: sources.filter { fileName($0) == "main.swift" } + sources.filter { fileName($0) != "main.swift" },
        tests: isDirectory(tests) ? try swiftFiles(tests) : [])
}

// The `.swift` files under `dir`, in order, without hidden directories.
func swiftFiles(_ dir: String) throws -> [String] {
    guard let names = directory(dir) else {
        throw UsageError(message: "cannot read '\(dir)': \(systemError())")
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
    return sortedPaths(out)
}

// Directory by directory, as Rust orders paths.
func sortedPaths(_ paths: [String]) -> [String] {
    return paths.sorted { $0.replacing("/", with: "\u{1}") < $1.replacing("/", with: "\u{1}") }
}

// Makes the package in `dir` what `o` compiles.
func usePackage(_ dir: String, _ o: inout Options) throws {
    let path = joinPath(dir, manifestName)
    if !FileManager.default.fileExists(atPath: path) {
        // The message comes with the usage text.
        throw NotPorted(what: "no input files")
    }
    let package = try loadPackage(dir)
    let build = package.buildDirectory
    if !makeDirectory(build) {
        throw UsageError(message: "cannot create '\(build)'")
    }
    o.stem = joinPath(build, package.manifest.name)
    try addPackage(package, &o)
}

// Makes the sources of `package` and of its dependencies what `o` compiles.
func addPackage(_ package: Package, _ o: inout Options) throws {
    o.module = package.module
    var packages: [Package] = []
    for d in try resolveDependencies(package, update: false) {
        packages.append(d.package)
        o.dependencies.append(d.package.module)
        for f in d.package.sources {
            o.fileModules[shownPath(f)] = d.package.module
        }
    }
    packages.append(package)
    for p in packages {
        o.inputs += p.sources.map { shownPath($0) }
        for l in p.manifest.link where !o.link.contains("-l" + l) {
            o.link.append("-l" + l)
        }
    }
    if o.command == "test" {
        o.inputs += package.tests.map { shownPath($0) }
    }
}

// `path` without `./` at its start.
func shownPath(_ path: String) -> String {
    var path = path
    while path.hasPrefix("./") {
        path = String(path.dropFirst(2))
    }
    return path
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
