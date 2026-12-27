// The commands that change a manifest or a registry: `add`, `publish` and
// `yank`. Ported from src/registry.rs and src/main.rs.
import Foundation

struct RegistryArguments {
    var registry: String? = nil
    // `publish --dry-run` or `yank --undo`.
    var flag = false
    var names: [String] = []
}

func parseRegistryArguments(_ args: [String]) throws -> RegistryArguments {
    var flag = ""
    var count = 1
    var usage = "add <name>[@<version>] [--registry <name>]"
    if args[0] == "publish" {
        flag = "--dry-run"
        count = 0
        usage = "publish [--registry <registry>] [--dry-run]"
    } else if args[0] == "yank" {
        flag = "--undo"
        count = 2
        usage = "yank [--undo] <name> <version> [--registry <registry>]"
    }
    let wrong = UsageError(message: "usage: tinyswift \(usage)")
    var out = RegistryArguments()
    var i = 1
    while i < args.count {
        let a = args[i]
        if a == "--registry" {
            i += 1
            if i >= args.count {
                throw wrong
            }
            out.registry = args[i]
        } else if a == flag {
            out.flag = true
        } else if a.hasPrefix("-") {
            throw wrong
        } else {
            out.names.append(a)
        }
        i += 1
    }
    if out.names.count != count {
        throw wrong
    }
    return out
}

// `add`, `publish` and `yank`. Returns the exit code.
func registryCommand(_ args: [String]) -> Int32 {
    do {
        let a = try parseRegistryArguments(args)
        switch args[0] {
        case "add":
            print(try addDependency(a))
        case "publish":
            print(try publish(a))
        default:
            print(try yank(a))
        }
        return 0
    } catch let e as UsageError {
        printError("error: \(e.message)")
    } catch {
        printError("error: \(error)")
    }
    return 1
}

// The registry `--registry` names: one of the package's `[registries]`, a
// directory or a URL; without it, the default one.
func chosenRegistry(_ package: Package?, _ name: String?) throws -> Registry {
    guard let n = name else {
        if let p = package {
            return try p.registry(nil, nil)
        }
        return try defaultRegistry()
    }
    if let p = package, p.manifest.registries[n] != nil {
        return try p.registry(n, nil)
    }
    return try parseRegistry(n, ".")
}

// Adds a dependency from a registry to the manifest: the newest version, or
// the one asked for.
func addDependency(_ a: RegistryArguments) throws -> String {
    let parts = a.names[0].split(separator: "@", maxSplits: 1, omittingEmptySubsequences: false).map { String($0) }
    let name = parts[0]
    let package = try loadPackage(".")
    if !isPackageName(name) {
        throw UsageError(message: "invalid package name '\(name)'")
    }
    if package.manifest.dependencies.contains(where: { $0.name == name }) {
        throw UsageError(message: "'\(name)' is already a dependency; edit its line in \(manifestName)")
    }
    var wanted = ""
    if parts.count > 1 {
        guard let r = parseRequirement(parts[1]) else {
            throw UsageError(message: "invalid version '\(parts[1])'")
        }
        wanted = r.text
    } else {
        let from = try package.registry(a.registry, nil)
        let all = try from.versions(name)
        let usable = all.filter { !$0.yanked }
        guard let newest = usable.last(where: { $0.version.pre.isEmpty }) ?? usable.last else {
            throw UsageError(message: "there is no package '\(name)' in the registry \(from.location)")
        }
        wanted = newest.version.text
    }
    var line = "\(name) = \"\(wanted)\""
    if let r = a.registry {
        line = "\(name) = { version = \"\(wanted)\", registry = \"\(r)\" }"
    }
    guard let old = try? String(contentsOfFile: manifestName, encoding: .utf8) else {
        throw UsageError(message: "cannot read '\(manifestName)'")
    }
    if !writeFile(manifestName, withDependency(old, line)) {
        throw UsageError(message: "cannot write '\(manifestName)'")
    }
    do {
        _ = try resolveDependencies(try loadPackage("."), update: false)
    } catch let e as UsageError {
        // The manifest stays as it was if the new dependency does not work.
        if !writeFile(manifestName, old) {
            throw UsageError(message: "cannot write '\(manifestName)'")
        }
        throw e
    }
    return "Added " + line
}

// The manifest `text` with `line` at the end of `[dependencies]`.
func withDependency(_ text: String, _ line: String) -> String {
    var lines = textLines(text)
    var start = -1
    var end = lines.count
    for i in 0..<lines.count {
        let l = withoutComment(lines[i])
        if l.hasPrefix("[") {
            if start >= 0 {
                end = i
                break
            }
            if l.dropFirst().dropLast().trimmingCharacters(in: .whitespaces) == "dependencies" {
                start = i
            }
        }
    }
    if start < 0 {
        lines += ["", "[dependencies]", line]
    } else {
        while end - 1 > start && lines[end - 1].trimmingCharacters(in: .whitespaces).isEmpty {
            end -= 1
        }
        lines.insert(line, at: end)
    }
    return lines.joined(separator: "\n") + "\n"
}

func readOnly(_ registry: Registry) -> UsageError {
    return UsageError(
        message: "\(registry.location) is read-only over the network; give the directory it is served from")
}

// The manifest that users of the package get. It names no paths or
// registries: they mean nothing there.
func publishedManifest(_ m: Manifest, _ version: Version, _ dependencies: [Requirement]) -> String {
    var text = "[package]\nname = \"\(m.name)\"\nversion = \"\(version.text)\"\n"
    if !m.link.isEmpty {
        text += "link = [\(m.link.map { "\"\($0)\"" }.joined(separator: ", "))]\n"
    }
    if !dependencies.isEmpty {
        text += "\n[dependencies]\n"
        for d in dependencies {
            text += "\(d.name) = \"\(d.versions.text)\"\n"
        }
    }
    return text
}

// The files of `package` that are published.
func publishedFiles(_ package: Package, _ version: Version, _ dependencies: [Requirement]) throws -> [ArchiveFile] {
    var files: [ArchiveFile] = []
    let extra = ["README.md", "LICENSE", "LICENSE.md", "LICENSE.txt", "NOTICE"].filter {
        FileManager.default.fileExists(atPath: joinPath(package.root, $0)) && !isDirectory(joinPath(package.root, $0))
    }
    for path in extra.map({ joinPath(package.root, $0) }) + package.sources {
        guard let data = readBytes(path) else {
            throw UsageError(message: "cannot read '\(path)'")
        }
        files.append(ArchiveFile(path: path, data: data))
    }
    let manifest = publishedManifest(package.manifest, version, dependencies)
    return [ArchiveFile(path: manifestName, data: Array(manifest.utf8))] + files.sorted { $0.path < $1.path }
}

// `Json` and `json` are one file on some systems, and `a-b` and `a_b` one
// module.
func canonicalName(_ name: String) -> String {
    return name.lowercased().replacing("-", with: "_")
}

// Whether the registry can take this version.
func checkNew(_ name: String, _ version: Version, _ registry: Registry) throws {
    if registry.isURL {
        throw readOnly(registry)
    }
    for other in directory(joinPath(registry.location, "index")) ?? [] {
        if other != name && canonicalName(other) == canonicalName(name) {
            throw UsageError(
                message: "the name '\(name)' is too close to the package '\(other)' in \(registry.location)")
        }
    }
    let published = try registry.versions(name)
    if published.contains(where: { compareVersions($0.version, version) == 0 }) {
        throw UsageError(
            message: "'\(name)' \(version.text) is already in \(registry.location), and a published version never changes; raise the version in \(manifestName)")
    }
}

// Checks the package as its users will get it, from the archive and with
// its dependencies from the registry, and adds it to the registry.
func publish(_ a: RegistryArguments) throws -> String {
    let package = try loadPackage(".")
    let registry = try chosenRegistry(package, a.registry)
    let m = package.manifest
    if !isPackageName(m.name) {
        throw UsageError(
            message: "'\(m.name)' cannot be published: a name starts with a letter and has at most 64 characters")
    }
    guard let version = parseVersion(m.version) else {
        throw UsageError(message: "the version '\(m.version)' in \(manifestName) must have the form 1.2.3")
    }
    if let main = package.sources.first(where: { fileName($0) == "main.swift" }) {
        throw UsageError(message: "only libraries can be published, and this package has \(main)")
    }
    var dependencies: [Requirement] = []
    for d in m.dependencies {
        guard let versions = d.version else {
            throw UsageError(
                message: "dependency '\(d.name)' needs a version to be published, such as { path = \"...\", version = \"1.0\" }")
        }
        if case .registry(let r) = d.source {
            let from = try package.registry(r, nil)
            if from != registry {
                throw UsageError(message: "dependency '\(d.name)' is from another registry (\(from.location))")
            }
        }
        dependencies.append(Requirement(name: d.name, versions: versions))
    }
    let files = try publishedFiles(package, version, dependencies)
    let archive = try packArchive(files)
    if archive.count > maxDownload {
        throw UsageError(message: "the package is too large to publish")
    }
    try checkNew(m.name, version, registry)

    let base = environment("TMPDIR") ?? "/tmp"
    let dir = joinPath(base.isEmpty ? "/tmp" : base, "tinyswift-publish-\(c_getpid())")
    _ = removeTree(dir)
    defer { _ = removeTree(dir) }
    try writeFiles(files, dir)
    let setting = registryVariable + "=" + registry.location
    if run(["env", setting, CommandLine.arguments[0], "check", dir]) != 0 {
        throw UsageError(
            message: "the package was not published, because it does not compile from its published files")
    }
    let what = "\(m.name) \(version.text)"
    if a.flag {
        let list = files.map { "    \($0.path) (\($0.data.count) bytes)" }.joined(separator: "\n")
        return "\(what) can be published to \(registry.location), with the files\n\(list)"
    }
    let release = Release(version: version, checksum: sha256(archive), dependencies: dependencies)
    let lock = try lockRegistry(registry)
    defer { _ = c_fclose(lock) }
    try checkNew(m.name, version, registry)
    // The archive first: the index never names a missing one.
    try replaceFile(joinPath(registry.location, archivePath(m.name, version)), archive)
    try editIndex(registry, m.name) { $0 + [release.line(m.name)] }
    return "Published \(what) to \(registry.location)\nsha256 \(release.checksum)"
}

struct IndexVersion: Decodable {
    let version: String?
}

// Withdraws a version from new uses, or takes that back. Packages that have
// it in their lock file keep it.
func yank(_ a: RegistryArguments) throws -> String {
    let package = try? loadPackage(".")
    let registry = try chosenRegistry(package, a.registry)
    let name = a.names[0]
    if !isPackageName(name) {
        throw UsageError(message: "invalid package name '\(name)'")
    }
    guard let version = parseVersion(a.names[1]) else {
        throw UsageError(message: "invalid version '\(a.names[1])'")
    }
    if registry.isURL {
        throw readOnly(registry)
    }
    let lock = try lockRegistry(registry)
    defer { _ = c_fclose(lock) }
    let published = try registry.versions(name)
    guard var release = published.first(where: { compareVersions($0.version, version) == 0 }) else {
        throw UsageError(message: "there is no '\(name)' \(version.text) in \(registry.location)")
    }
    release.yanked = !a.flag
    let new = release.line(name)
    try editIndex(registry, name) { lines in
        lines.map { line in
            let l = try? JSONDecoder().decode(IndexVersion.self, from: Data(line.utf8))
            return l?.version == version.text ? new : line
        }
    }
    return "\(a.flag ? "Restored" : "Yanked") \(name) \(version.text) in \(registry.location)"
}

// Keeps other processes from changing the registry until the file is
// closed.
func lockRegistry(_ registry: Registry) throws -> UnsafeMutableRawPointer {
    let path = joinPath(registry.location, ".lock")
    guard let file = openFile(path, "a") else {
        throw UsageError(message: "cannot lock '\(path)'")
    }
    // LOCK_EX.
    if c_flock(c_fileno(file), 2) != 0 {
        _ = c_fclose(file)
        throw UsageError(message: "cannot lock '\(path)'")
    }
    return file
}

func editIndex(_ registry: Registry, _ name: String, _ edit: ([String]) -> [String]) throws {
    let path = joinPath(joinPath(registry.location, "index"), name)
    var lines: [String] = []
    if FileManager.default.fileExists(atPath: path) {
        guard let text = try? String(contentsOfFile: path, encoding: .utf8) else {
            throw UsageError(message: "cannot read '\(path)'")
        }
        lines = textLines(text)
    }
    try replaceFile(path, Array((edit(lines).joined(separator: "\n") + "\n").utf8))
}

// Writes a file so that readers see the old contents or the new ones.
func replaceFile(_ path: String, _ data: [UInt8]) throws {
    let dir = parentPath(path) ?? "."
    let new = joinPath(dir, ".new-\(c_getpid())")
    if !makeDirectory(dir) || !writeBytes(new, data) || !renameFile(new, path) {
        throw UsageError(message: "cannot write '\(path)'")
    }
}
