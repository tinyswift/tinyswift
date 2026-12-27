// Package registries: published packages, by name and version. A registry
// is a directory of static files, used from disk or served by a web server:
//
//     index/<Name>                          one line of JSON per version
//     packages/<Name>/<Name>-<version>.tar  its sources and manifest
//
// Ported from src/registry.rs, which says more about them.
import Foundation

let registryVariable = "TINYSWIFT_REGISTRY"

// The version of the index's format. Lines of a later format are left to
// later compilers.
let indexFormat = 1

// The largest index file or archive accepted, in bytes.
let maxDownload = 64 << 20

struct Registry: Equatable {
    // A URL without a `/` at the end, or an absolute directory.
    let location: String
    let isURL: Bool

    // As in the lock file of the package in `base`.
    func source(_ base: String) -> String {
        return "registry+" + (isURL ? location : relativePath(from: base, to: location))
    }

    // The contents of a file of the registry, or nil if there is no such
    // file.
    func read(_ path: String) throws -> [UInt8]? {
        var data: [UInt8]? = nil
        if isURL {
            data = try download(location + "/" + path)
        } else {
            let file = joinPath(location, path)
            data = isDirectory(file) ? nil : readBytes(file)
            if data == nil && FileManager.default.fileExists(atPath: file) {
                throw UsageError(message: "cannot read '\(file)'")
            }
        }
        if let d = data, d.count > maxDownload {
            throw UsageError(message: "'\(path)' in the registry is too large")
        }
        return data
    }

    // The published versions of `name`, oldest first; none for a package
    // that is not in the registry.
    func versions(_ name: String) throws -> [Release] {
        guard let data = try read("index/" + name) else {
            return []
        }
        do {
            return try parseIndex(name, String(decoding: data, as: UTF8.self))
        } catch let e as UsageError {
            throw UsageError(message: "the registry \(location) has a damaged index for '\(name)': \(e.message)")
        }
    }

    // The files of a version, after checking the archive's checksum.
    func files(_ name: String, _ release: Release) throws -> [ArchiveFile] {
        let path = archivePath(name, release.version)
        guard let data = try read(path) else {
            throw UsageError(message: "the registry \(location) has no file '\(path)'")
        }
        let what = "'\(name)' \(release.version.text)"
        let actual = sha256(data)
        if actual != release.checksum {
            throw UsageError(
                message: "the archive of \(what) from \(location) has the checksum \(actual), not \(release.checksum) as expected")
        }
        do {
            return try unpackArchive(data)
        } catch let e as UsageError {
            throw UsageError(message: "\(what) from \(location): \(e.message)")
        }
    }

    // Puts the sources of a version under `parent`, unless they are there
    // already, and returns their directory.
    func fetch(_ name: String, _ release: Release, _ parent: String) throws -> String {
        let full = "\(name)-\(release.version.text)"
        let dir = joinPath(parent, full)
        func isPresent() -> Bool {
            let marker = joinPath(dir, ".checksum")
            return (try? String(contentsOfFile: marker, encoding: .utf8)) == release.checksum
        }
        if isPresent() {
            return dir
        }
        let files = try files(name, release)
        // Unpacked beside it and then renamed, so that a build never sees
        // half a package.
        let new = joinPath(parent, ".new-\(full)-\(c_getpid())")
        _ = removeTree(new)
        defer { _ = removeTree(new) }
        let failure = UsageError(message: "cannot write '\(dir)'")
        if !makeDirectory(new) {
            throw failure
        }
        try writeFiles(files, new)
        if !writeFile(joinPath(new, ".checksum"), release.checksum) {
            throw failure
        }
        if isDirectory(dir) && !isPresent() && !removeTree(dir) {
            throw failure
        }
        // Another process may have put the same package there.
        if !renameFile(new, dir) && !isPresent() {
            throw failure
        }
        return dir
    }
}

// The first part of `text` before `separator`.
func upTo(_ separator: String, _ text: String) -> String {
    return text.components(separatedBy: separator)[0]
}

// A registry from a manifest, an option or the environment: an `https` URL,
// or a directory relative to `base`. Plain `http` is for this machine only,
// since nothing else vouches for the index.
func parseRegistry(_ text: String, _ base: String) throws -> Registry {
    let parts = text.components(separatedBy: "://")
    if parts.count == 1 {
        let dir = text.hasPrefix("/") ? text : joinPath(base, text)
        guard let real = realPath(dir), isDirectory(real) else {
            throw UsageError(message: "there is no registry directory '\(dir)'")
        }
        return Registry(location: real, isURL: false)
    }
    let host = upTo("/", parts[1])
    let name = host.hasPrefix("[") ? upTo("]", host) + (host.contains("]") ? "]" : "") : upTo(":", host)
    let bad = text.contains { $0 == "?" || $0 == "#" || $0 == "\\" || $0.isWhitespace }
    if name.isEmpty || host.contains("@") || bad {
        throw UsageError(message: "invalid registry URL '\(text)'")
    }
    if parts[0] == "http" {
        if !["localhost", "127.0.0.1", "[::1]"].contains(name) {
            throw UsageError(message: "the registry '\(text)' must use https")
        }
    } else if parts[0] != "https" {
        throw UsageError(message: "the registry '\(text)' must be an https URL or a directory")
    }
    var url = text
    while url.hasSuffix("/") {
        url = String(url.dropLast())
    }
    return Registry(location: url, isURL: true)
}

// The registry in `TINYSWIFT_REGISTRY`.
func defaultRegistry() throws -> Registry {
    if let r = environment(registryVariable), !r.isEmpty {
        return try parseRegistry(r, ".")
    }
    throw UsageError(
        message: "no package registry is set: add 'default = \"<URL or directory>\"' under [registries] in \(manifestName), or set \(registryVariable)")
}

extension Package {
    // The registry `name` of the manifest's `[registries]`, or without a
    // name the default one: the manifest's, else `parent`'s (the package
    // being built), else `TINYSWIFT_REGISTRY`.
    func registry(_ name: String?, _ parent: Package?) throws -> Registry {
        if let location = manifest.registries[name ?? "default"] {
            return try parseRegistry(location, root)
        }
        if let n = name {
            throw UsageError(message: "there is no registry '\(n)' under [registries]")
        }
        if let p = parent, let location = p.manifest.registries["default"] {
            return try parseRegistry(location, p.root)
        }
        return try defaultRegistry()
    }
}

// Downloads a file with `curl`; nil if the server has no such file.
func download(_ url: String) throws -> [UInt8]? {
    var command = [
        "curl", "--silent", "--show-error", "--location", "--globoff", "--connect-timeout", "20", "--max-filesize",
        String(maxDownload), "--write-out", "\n%{http_code}",
    ]
    if url.hasPrefix("https:") {
        command += ["--proto", "=https"]
    } else {
        command += ["--proto", "=http,https", "--noproxy", "*"]
    }
    let r = capture(command + ["--url", url])
    if r.code == 127 {
        throw UsageError(message: "cannot run curl")
    }
    if r.code != 0 {
        let why = r.errors.trimmingCharacters(in: .whitespacesAndNewlines)
        throw UsageError(message: "cannot download \(url): \(why)")
    }
    // The last line is the status.
    var end = r.bytes.count - 1
    while end > 0 && r.bytes[end] != 10 {
        end -= 1
    }
    let status = String(decoding: Array(r.bytes[(end + 1)...]), as: UTF8.self)
    switch status {
    case "200":
        return Array(r.bytes[0..<end])
    case "404", "410":
        return nil
    default:
        throw UsageError(message: "cannot download \(url): HTTP status \(status)")
    }
}

func archivePath(_ name: String, _ version: Version) -> String {
    return "packages/\(name)/\(name)-\(version.text).tar"
}

// A requirement on a package of the same registry.
struct Requirement {
    let name: String
    let versions: VersionRequirement
}

// A published version of a package: a line of the index.
struct Release {
    let version: Version
    // The SHA-256 of the archive.
    let checksum: String
    let dependencies: [Requirement]
    // Withdrawn: used only by packages that have it in their lock file.
    var yanked = false

    // Its line in the index of `name`. Nothing in it needs escapes.
    func line(_ name: String) -> String {
        let deps = dependencies.map { "{\"name\":\"\($0.name)\",\"version\":\"\($0.versions.text)\"}" }
        return "{\"format\":\(indexFormat),\"name\":\"\(name)\",\"version\":\"\(version.text)\",\"checksum\":\"\(checksum)\","
            + "\"dependencies\":[\(deps.joined(separator: ","))],\"yanked\":\(yanked)}"
    }
}

func isChecksum(_ s: String) -> Bool {
    return s.utf8.count == 64 && s.allSatisfy { ($0 >= "0" && $0 <= "9") || ($0 >= "a" && $0 <= "f") }
}

struct IndexFormat: Decodable {
    let format: Int?
}

struct IndexRequirement: Decodable {
    let name: String
    let version: String
}

struct IndexLine: Decodable {
    let name: String
    let version: String
    let checksum: String
    let dependencies: [IndexRequirement]
    let yanked: Bool?
}

func parseIndex(_ name: String, _ text: String) throws -> [Release] {
    var out: [Release] = []
    var number = 0
    for line in textLines(text) {
        number += 1
        if line.trimmingCharacters(in: .whitespacesAndNewlines).isEmpty {
            continue
        }
        let data = Data(line.utf8)
        let invalid = UsageError(message: "line \(number) is not valid")
        guard let head = try? JSONDecoder().decode(IndexFormat.self, from: data) else {
            throw invalid
        }
        guard let format = head.format, format <= indexFormat else {
            continue
        }
        guard let l = try? JSONDecoder().decode(IndexLine.self, from: data), l.name == name, isChecksum(l.checksum),
            let version = parseVersion(l.version)
        else {
            throw invalid
        }
        var dependencies: [Requirement] = []
        for d in l.dependencies {
            guard isPackageName(d.name), let versions = parseRequirement(d.version) else {
                throw invalid
            }
            dependencies.append(Requirement(name: d.name, versions: versions))
        }
        if out.contains(where: { compareVersions($0.version, version) == 0 }) {
            throw UsageError(message: "version \(version.text) is there twice")
        }
        out.append(
            Release(version: version, checksum: l.checksum, dependencies: dependencies, yanked: l.yanked ?? false))
    }
    return out.sorted { compareVersions($0.version, $1.version) < 0 }
}
