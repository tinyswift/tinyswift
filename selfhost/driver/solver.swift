// Chooses the versions of packages from registries. Ported from
// src/registry.rs.

// A requirement on a package of a registry.
struct Want {
    let name: String
    let registry: Registry
    let versions: VersionRequirement
    // Who requires it, for messages.
    let by: String
}

// The version chosen for a package.
struct Pick {
    let name: String
    let registry: Registry
    let release: Release
}

// A package from elsewhere (a path or git), which stands in for the
// registry's.
struct LocalPackage {
    let version: Version?
}

// Choices to try before giving up on requirements that keep conflicting.
let maxChoices = 20_000

// Chooses a version for every package in some requirements and everything
// they need: one version per package, since all of them become one program.
// Prefers the version in the lock file, then the newest one.
final class VersionSolver {
    let locked: (String, Registry) -> Release?
    let local: [String: LocalPackage]
    // Whether to use only what the lock file has, instead of the index.
    let lockOnly: Bool
    var known: [String: [Release]] = [:]
    var wants: [Want] = []
    var picks: [String: Pick] = [:]
    // The first reason that some choice failed, and the choices tried.
    var conflict: String? = nil
    var steps = 0

    init(lockOnly: Bool, local: [String: LocalPackage], locked: @escaping (String, Registry) -> Release?) {
        self.lockOnly = lockOnly
        self.local = local
        self.locked = locked
    }

    // The choices for `wants`, in the order of their names.
    func solve(_ wants: [Want]) throws -> [Pick] {
        try add(wants)
        if try search() {
            return picks.values.sorted { $0.name < $1.name }
        }
        throw UsageError(message: conflict ?? "no versions of the dependencies fit together")
    }

    // Adds requirements, leaving out those on local packages.
    func add(_ more: [Want]) throws {
        for w in more {
            if let here = local[w.name] {
                let needs = "\(w.by) requires '\(w.name)' \(w.versions.text), but"
                guard let v = here.version else {
                    throw UsageError(message: "\(needs) it has no such version here")
                }
                if !w.versions.matches(v) {
                    throw UsageError(message: "\(needs) its version here is \(v.text)")
                }
                continue
            }
            if let o = wants.first(where: { $0.name == w.name && $0.registry != w.registry }) {
                throw UsageError(
                    message: "dependency '\(w.name)' comes from two places: \(o.registry.location) and \(w.registry.location)")
            }
            wants.append(w)
        }
    }

    func versions(_ name: String, _ registry: Registry) throws -> [Release] {
        if let v = known[name] {
            return v
        }
        var found: [Release] = []
        if !lockOnly {
            found = try registry.versions(name)
        } else if let r = locked(name, registry) {
            found = [r]
        }
        known[name] = found
        return found
    }

    // The versions that meet every requirement on `name`, best first.
    func candidates(_ name: String, _ registry: Registry) throws -> [Release] {
        let kept = locked(name, registry)
        func isKept(_ r: Release) -> Bool {
            return kept.map { compareVersions($0.version, r.version) == 0 } ?? false
        }
        let needs = wants.filter { $0.name == name }
        let all = try versions(name, registry)
        let fitting = all.filter { r in
            (!r.yanked || isKept(r)) && needs.allSatisfy { $0.versions.matches(r.version) }
        }
        return fitting.filter { isKept($0) } + fitting.filter { !isKept($0) }.reversed()
    }

    func search() throws -> Bool {
        steps += 1
        if steps > maxChoices {
            let why = conflict.map { "; for one: " + $0 } ?? ""
            throw UsageError(
                message: "gave up looking for versions of the dependencies that fit together\(why)")
        }
        // The package with the fewest choices goes first.
        var next: Want? = nil
        var choices: [Release] = []
        var seen: [String: Bool] = [:]
        for w in wants where picks[w.name] == nil && seen[w.name] == nil {
            seen[w.name] = true
            let c = try candidates(w.name, w.registry)
            if next == nil || c.count < choices.count {
                next = w
                choices = c
            }
        }
        guard let want = next else {
            return true
        }
        if choices.isEmpty {
            try note(want.name, want.registry)
            return false
        }
        for release in choices {
            let before = wants.count
            do {
                try add(
                    release.dependencies.map {
                        Want(
                            name: $0.name, registry: want.registry, versions: $0.versions,
                            by: "\(want.name) \(release.version.text)")
                })
            } catch let e as UsageError {
                conflict = conflict ?? e.message
                wants.removeLast(wants.count - before)
                continue
            }
            picks[want.name] = Pick(name: want.name, registry: want.registry, release: release)
            // A new requirement on a package already chosen.
            var broken: String? = nil
            for w in wants[before...] {
                if broken == nil, let p = picks[w.name], !w.versions.matches(p.release.version) {
                    broken = w.name
                }
            }
            if let name = broken {
                try note(name, want.registry)
            } else if try search() {
                return true
            }
            picks[want.name] = nil
            wants.removeLast(wants.count - before)
        }
        return false
    }

    // Records why no version of `name` fits, if it is the first conflict.
    func note(_ name: String, _ registry: Registry) throws {
        if conflict != nil {
            return
        }
        let all = try versions(name, registry)
        let needs = wants.filter { $0.name == name }
        if all.isEmpty {
            let by = needs.first?.by ?? ""
            conflict = "there is no package '\(name)' in the registry \(registry.location) (\(by) requires it)"
            return
        }
        let reasons = needs.map { "\($0.by) requires \($0.versions.text)" }.joined(separator: ", ")
        var has: [String] = []
        for r in all.reversed() where has.count < 8 {
            has.append(r.version.text + (r.yanked ? " (yanked)" : ""))
        }
        let more = all.count > 8 ? ", ..." : ""
        conflict = "no version of '\(name)' fits: \(reasons); it has \(has.joined(separator: ", "))\(more)"
    }
}
