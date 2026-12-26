//! Packages: a directory with a `tinyswift.toml` manifest and its sources
//! under `Sources/`, built as one module, and its dependencies: library
//! packages (no `main.swift`) from a path, a git repository or a registry
//! (see `registry`), pinned in `tinyswift.lock`. A dependency's sources are compiled together with the
//! package that uses it, and `import Name` names it.

use std::collections::HashMap;
use std::path::{Path, PathBuf};

use crate::modules::Modules;
use crate::registry::{self, Entry, Registry, Solver, Want};
use crate::semver::{Version, VersionReq};

pub const MANIFEST: &str = "tinyswift.toml";
pub const LOCKFILE: &str = "tinyswift.lock";

/// The parsed `tinyswift.toml`.
#[derive(Debug, PartialEq)]
pub struct Manifest {
    pub name: String,
    pub version: String,
    pub dependencies: Vec<Dependency>,
    /// `link = ["ssl", "crypto"]`: C libraries to link with (`-l`).
    pub link: Vec<String>,
    /// `[registries]`: names and locations. `default` is for dependencies
    /// that name none.
    pub registries: Vec<(String, String)>,
}

/// An entry of `[dependencies]`.
#[derive(Clone, Debug, PartialEq)]
pub struct Dependency {
    pub name: String,
    pub source: Source,
    /// The versions it may have: always there for a registry, and for a
    /// path what `publish` records (and the package there must meet).
    pub version: Option<VersionReq>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Source {
    /// `{ path = "../lib" }`, relative to the package that declares it.
    Path(String),
    /// `{ git = "url" }` with an optional `rev`, `tag` or `branch`.
    Git { url: String, rev: GitRev },
    /// `"1.2"`, or `{ version = "1.2", registry = "name" }` with one of
    /// `[registries]`.
    Registry(Option<String>),
}

#[derive(Clone, Debug, PartialEq)]
pub enum GitRev {
    /// The repository's default branch.
    Default,
    Rev(String),
    Tag(String),
    Branch(String),
}

/// A string value: `"..."` without quotes or backslashes inside.
fn string_value(value: &str) -> Option<String> {
    value
        .strip_prefix('"')
        .and_then(|v| v.strip_suffix('"'))
        .filter(|v| !v.contains('"') && !v.contains('\\'))
        .map(String::from)
}

/// An array of strings: `["a", "b"]`.
fn string_array(value: &str) -> Option<Vec<String>> {
    let inner = value.strip_prefix('[')?.strip_suffix(']')?.trim();
    if inner.is_empty() {
        return Some(Vec::new());
    }
    inner.split(',').map(|s| s.trim()).filter(|s| !s.is_empty()).map(string_value).collect()
}

/// An inline table of strings: `{ key = "value", ... }`.
fn inline_table(value: &str) -> Option<Vec<(String, String)>> {
    let mut rest = value.strip_prefix('{')?.strip_suffix('}')?.trim();
    let mut out = Vec::new();
    while !rest.is_empty() {
        let (key, after) = rest.split_once('=')?;
        let after = after.trim_start().strip_prefix('"')?;
        let end = after.find('"')?;
        out.push((key.trim().to_string(), after[..end].to_string()));
        rest = after[end + 1..].trim_start();
        rest = rest.strip_prefix(',').unwrap_or(rest).trim_start();
    }
    Some(out)
}

fn valid_name(name: &str) -> bool {
    !name.is_empty() && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-')
}

impl Manifest {
    /// Parses the manifest. It is a small subset of TOML: `[package]` with
    /// string values `name` (required) and `version` and an array of
    /// strings `link` (C libraries), `[dependencies]` with a version or an
    /// inline table per dependency, and `[registries]`.
    pub fn parse(text: &str) -> Result<Manifest, String> {
        let mut section = String::new();
        let (mut name, mut version) = (None, None);
        let mut dependencies: Vec<Dependency> = Vec::new();
        let mut link = Vec::new();
        let mut registries: Vec<(String, String)> = Vec::new();
        for (i, raw) in text.lines().enumerate() {
            let line = strip_comment(raw).trim();
            let at = |msg: &str| format!("{MANIFEST}:{}: {msg}", i + 1);
            if line.is_empty() {
                continue;
            }
            if let Some(s) = line.strip_prefix('[') {
                section = s.strip_suffix(']').ok_or_else(|| at("expected ']'"))?.trim().to_string();
                if !matches!(section.as_str(), "package" | "dependencies" | "registries") {
                    return Err(at(&format!("unknown section '[{section}]'")));
                }
                continue;
            }
            let (key, value) = line.split_once('=').ok_or_else(|| at("expected 'key = \"value\"'"))?;
            let (key, value) = (key.trim(), value.trim());
            match section.as_str() {
                "package" if key == "link" => {
                    let libs = string_array(value)
                        .ok_or_else(|| at("the value of 'link' must be an array of strings, like [\"ssl\"]"))?;
                    if let Some(bad) = libs.iter().find(|l| {
                        l.is_empty()
                            || l.starts_with('-')
                            || !l.chars().all(|c| c.is_alphanumeric() || "_-.+".contains(c))
                    }) {
                        return Err(at(&format!("invalid library name '{bad}'")));
                    }
                    link = libs;
                }
                "package" => {
                    let value =
                        string_value(value).ok_or_else(|| at(&format!("the value of '{key}' must be a string")))?;
                    match key {
                        "name" => name = Some(value),
                        "version" => version = Some(value),
                        _ => return Err(at(&format!("unknown key '{key}'"))),
                    }
                }
                "dependencies" => {
                    if !valid_name(key) {
                        return Err(at(&format!("invalid dependency name '{key}'")));
                    }
                    if dependencies.iter().any(|d| d.name == key) {
                        return Err(at(&format!("duplicate dependency '{key}'")));
                    }
                    dependencies.push(dependency(key, value).map_err(|e| at(&e))?);
                }
                "registries" => {
                    let location = string_value(value)
                        .filter(|v| !v.is_empty())
                        .ok_or_else(|| at(&format!("the registry '{key}' must be a string: a URL or a directory")))?;
                    if !valid_name(key) || registries.iter().any(|(n, _)| n == key) {
                        return Err(at(&format!("invalid or duplicate registry name '{key}'")));
                    }
                    registries.push((key.to_string(), location));
                }
                _ => return Err(at(&format!("'{key}' must be in the [package] section"))),
            }
        }
        let name = name.ok_or_else(|| format!("{MANIFEST}: missing 'name' in [package]"))?;
        if !valid_name(&name) {
            return Err(format!("{MANIFEST}: invalid package name '{name}' (use letters, digits, '_' and '-')"));
        }
        Ok(Manifest { name, version: version.unwrap_or_else(|| "0.1.0".into()), dependencies, link, registries })
    }
}

/// An entry of `[dependencies]`: a version, or a table that says where the
/// package comes from.
fn dependency(key: &str, value: &str) -> Result<Dependency, String> {
    let needs = || format!("dependency '{key}' needs a source: a version, {{ path = \"...\" }} or {{ git = \"...\" }}");
    let table = match string_value(value) {
        Some(version) => vec![("version".to_string(), version)],
        None => inline_table(value).ok_or_else(needs)?,
    };
    let get = |k: &str| table.iter().find(|(n, _)| n == k).map(|(_, v)| v.clone());
    if let Some((k, _)) = table
        .iter()
        .find(|(k, _)| !matches!(k.as_str(), "path" | "git" | "rev" | "tag" | "branch" | "version" | "registry"))
    {
        return Err(format!("unknown key '{k}' in dependency '{key}'"));
    }
    let version =
        match get("version") {
            Some(v) => Some(VersionReq::parse(&v).ok_or_else(|| {
                format!("invalid version '{v}' in dependency '{key}' (use \"1.2\" or \">=1.2, <1.5\")")
            })?),
            None => None,
        };
    let revs = ["rev", "tag", "branch"].iter().filter(|k| get(k).is_some()).count();
    let source = match (get("path"), get("git"), get("registry")) {
        (Some(p), None, None) if revs == 0 => Source::Path(p),
        (None, Some(_), None) if version.is_some() => {
            return Err(format!("dependency '{key}' is from git: use rev, tag or branch, not version"));
        }
        (None, Some(url), None) if revs <= 1 => {
            let rev = if let Some(r) = get("rev") {
                GitRev::Rev(r)
            } else if let Some(t) = get("tag") {
                GitRev::Tag(t)
            } else if let Some(b) = get("branch") {
                GitRev::Branch(b)
            } else {
                GitRev::Default
            };
            Source::Git { url, rev }
        }
        (None, Some(_), None) => {
            return Err(format!("dependency '{key}' may have only one of rev, tag and branch"));
        }
        (None, None, registry) if version.is_some() && revs == 0 => {
            if !registry::is_package_name(key) {
                return Err(format!("'{key}' cannot be the name of a package in a registry"));
            }
            Source::Registry(registry)
        }
        _ => return Err(needs()),
    };
    Ok(Dependency { name: key.to_string(), source, version })
}

/// Drops a `#` comment, unless the `#` is inside a string.
fn strip_comment(line: &str) -> &str {
    let mut in_str = false;
    for (i, c) in line.char_indices() {
        match c {
            '"' => in_str = !in_str,
            '#' if !in_str => return &line[..i],
            _ => {}
        }
    }
    line
}

/// A package found on disk.
#[derive(Debug)]
pub struct Package {
    pub root: PathBuf,
    pub manifest: Manifest,
    /// The source files, `main.swift` first, then the rest in path order.
    pub sources: Vec<PathBuf>,
    /// The test files, under `Tests/`, in path order.
    pub tests: Vec<PathBuf>,
}

impl Package {
    /// Loads the package whose manifest is in `root`.
    pub fn load(root: &Path) -> Result<Package, String> {
        let mpath = root.join(MANIFEST);
        let text = std::fs::read_to_string(&mpath).map_err(|e| format!("cannot read '{}': {e}", mpath.display()))?;
        let manifest = Manifest::parse(&text)?;
        let src = root.join("Sources");
        let mut sources = Vec::new();
        collect_swift(&src, &mut sources).map_err(|e| format!("cannot read '{}': {e}", src.display()))?;
        sources.sort_by_key(|p| (p.file_name().is_none_or(|n| n != "main.swift"), p.clone()));
        if sources.is_empty() {
            return Err(format!("no Swift files in '{}'", src.display()));
        }
        let mut tests = Vec::new();
        let tdir = root.join("Tests");
        if tdir.is_dir() {
            collect_swift(&tdir, &mut tests).map_err(|e| format!("cannot read '{}': {e}", tdir.display()))?;
            tests.sort();
        }
        Ok(Package { root: root.to_path_buf(), manifest, sources, tests })
    }

    /// The Swift module name: the package name with `-` as `_`.
    pub fn module(&self) -> String {
        self.manifest.name.replace('-', "_")
    }

    /// The modules a build of the package is made of, with its
    /// dependencies `deps`; `name` gives the names of source files.
    pub fn modules(&self, deps: &[Resolved], name: impl Fn(&Path) -> String) -> Modules {
        let files = |d: &Resolved| d.package.sources.iter().map(|s| (name(s), d.module())).collect::<Vec<_>>();
        Modules {
            root: self.module(),
            names: deps.iter().map(Resolved::module).collect(),
            files: deps.iter().flat_map(files).collect(),
        }
    }

    /// The registry `name` of the manifest's `[registries]`, or without a
    /// name the default one: the manifest's, else `root`'s (the package
    /// being built), else `TINYSWIFT_REGISTRY`.
    pub fn registry(&self, name: Option<&str>, root: Option<&Package>) -> Result<Registry, String> {
        let find = |p: &Package, n: &str| {
            let (_, location) = p.manifest.registries.iter().find(|(r, _)| r == n)?;
            Some(Registry::parse(location, &p.root))
        };
        match name {
            Some(n) => find(self, n).unwrap_or_else(|| Err(format!("there is no registry '{n}' under [registries]"))),
            None => {
                find(self, "default").or_else(|| root.and_then(|r| find(r, "default"))).unwrap_or_else(default_registry)
            }
        }
    }

    /// Where build products go.
    pub fn build_dir(&self) -> PathBuf {
        self.root.join(".build")
    }
}

/// The registry in `TINYSWIFT_REGISTRY`.
pub fn default_registry() -> Result<Registry, String> {
    match std::env::var(registry::REGISTRY_ENV) {
        Ok(r) if !r.is_empty() => Registry::parse(&r, Path::new(".")),
        _ => Err(format!(
            "no package registry is set: add 'default = \"<URL or directory>\"' under [registries] in {MANIFEST}, or \
             set {}",
            registry::REGISTRY_ENV
        )),
    }
}

/// A dependency, found and checked out.
#[derive(Debug)]
pub struct Resolved {
    pub name: String,
    /// Where it comes from, as recorded in the lock file: `path+<dir>`,
    /// `git+<url>` or `registry+<URL or dir>`.
    pub source: String,
    /// For a git dependency: the commit.
    pub rev: Option<String>,
    /// For a dependency from a registry: its version there.
    pub entry: Option<Entry>,
    pub package: Package,
}

impl Resolved {
    pub fn module(&self) -> String {
        self.package.module()
    }
}

/// A `tinyswift.lock` entry.
#[derive(Clone, Debug, PartialEq)]
struct Locked {
    name: String,
    source: String,
    rev: Option<String>,
    version: Option<Version>,
    checksum: Option<String>,
    /// `None` if there is a requirement this compiler cannot read.
    dependencies: Option<Vec<(String, VersionReq)>>,
}

impl Locked {
    /// The version of a registry's package, if the entry is complete.
    fn entry(&self) -> Option<Entry> {
        Some(Entry {
            version: self.version.clone()?,
            checksum: self.checksum.clone()?,
            dependencies: self.dependencies.clone()?,
            yanked: false,
        })
    }
}

fn read_lock(path: &Path) -> Vec<Locked> {
    let Ok(text) = std::fs::read_to_string(path) else { return Vec::new() };
    let mut out: Vec<Locked> = Vec::new();
    for line in text.lines().map(|l| strip_comment(l).trim()) {
        if line == "[[package]]" {
            out.push(Locked {
                name: String::new(),
                source: String::new(),
                rev: None,
                version: None,
                checksum: None,
                dependencies: Some(Vec::new()),
            });
            continue;
        }
        let (Some(last), Some((k, v))) = (out.last_mut(), line.split_once('=')) else { continue };
        if k.trim() == "dependencies" {
            // `["Net >=1.0, <3"]`: a requirement may have commas itself, so
            // the items are what is between quotes.
            let items = v.split('"').skip(1).step_by(2);
            last.dependencies = items
                .map(|i| {
                    let (name, req) = i.split_once(' ')?;
                    registry::is_package_name(name).then_some(())?;
                    Some((name.to_string(), VersionReq::parse(req)?))
                })
                .collect();
            continue;
        }
        let Some(v) = string_value(v.trim()) else { continue };
        match k.trim() {
            "version" => last.version = Version::parse(&v),
            "checksum" => last.checksum = Some(v).filter(|c| registry::is_checksum(c)),
            "name" => last.name = v,
            "source" => last.source = v,
            "rev" => last.rev = Some(v),
            _ => {}
        }
    }
    out
}

fn write_lock(path: &Path, deps: &[Resolved]) -> Result<(), String> {
    let mut text =
        String::from("# Generated by tinyswift: the exact version of every dependency. Do not edit.\nversion = 1\n");
    let mut sorted: Vec<&Resolved> = deps.iter().collect();
    sorted.sort_by(|a, b| a.name.cmp(&b.name));
    for d in sorted {
        text.push_str(&format!("\n[[package]]\nname = \"{}\"\nsource = \"{}\"\n", d.name, d.source));
        if let Some(rev) = &d.rev {
            text.push_str(&format!("rev = \"{rev}\"\n"));
        }
        if let Some(e) = &d.entry {
            text.push_str(&format!("version = \"{}\"\nchecksum = \"{}\"\n", e.version, e.checksum));
            if !e.dependencies.is_empty() {
                let deps: Vec<String> = e.dependencies.iter().map(|(n, r)| format!("\"{n} {r}\"")).collect();
                text.push_str(&format!("dependencies = [{}]\n", deps.join(", ")));
            }
        }
    }
    if std::fs::read_to_string(path).is_ok_and(|old| old == text) {
        return Ok(());
    }
    std::fs::write(path, text).map_err(|e| format!("cannot write '{}': {e}", path.display()))
}

/// `to` relative to `from` (both absolute), with `/` separators.
fn relative(from: &Path, to: &Path) -> String {
    let (f, t): (Vec<_>, Vec<_>) = (from.components().collect(), to.components().collect());
    let common = f.iter().zip(&t).take_while(|(a, b)| a == b).count();
    let mut parts: Vec<String> = vec!["..".into(); f.len() - common];
    parts.extend(t[common..].iter().map(|c| c.as_os_str().to_string_lossy().to_string()));
    if parts.is_empty() { ".".into() } else { parts.join("/") }
}

fn git(dir: Option<&Path>, args: &[&str]) -> Result<String, String> {
    let mut cmd = std::process::Command::new("git");
    if let Some(d) = dir {
        cmd.arg("-C").arg(d);
    }
    let out = cmd.args(args).output().map_err(|e| format!("cannot run git: {e}"))?;
    if !out.status.success() {
        return Err(format!("git {} failed: {}", args.join(" "), String::from_utf8_lossy(&out.stderr).trim()));
    }
    Ok(String::from_utf8_lossy(&out.stdout).trim().to_string())
}

/// Checks out `url` in `dir` at the locked commit, or else at `rev`;
/// returns the commit.
fn checkout(url: &str, dir: &Path, rev: &GitRev, locked: Option<&str>) -> Result<String, String> {
    if dir.join(".git").exists() && git(Some(dir), &["remote", "get-url", "origin"]).ok().as_deref() != Some(url) {
        std::fs::remove_dir_all(dir).map_err(|e| format!("cannot remove '{}': {e}", dir.display()))?;
    }
    if !dir.join(".git").exists() {
        std::fs::create_dir_all(dir.parent().unwrap())
            .map_err(|e| format!("cannot create '{}': {e}", dir.display()))?;
        git(None, &["clone", "--quiet", "--", url, &dir.to_string_lossy()])?;
    } else if locked.is_none_or(|c| git(Some(dir), &["cat-file", "-e", &format!("{c}^{{commit}}")]).is_err()) {
        git(Some(dir), &["fetch", "--quiet", "--tags", "--force", "origin", "+refs/heads/*:refs/remotes/origin/*"])?;
    }
    let target = match (locked, rev) {
        (Some(c), _) => c.to_string(),
        (None, GitRev::Default) => "origin/HEAD".into(),
        (None, GitRev::Rev(r)) => r.clone(),
        (None, GitRev::Tag(t)) => format!("refs/tags/{t}"),
        (None, GitRev::Branch(b)) => format!("origin/{b}"),
    };
    let commit = git(Some(dir), &["rev-parse", "--verify", "--quiet", &format!("{target}^{{commit}}")])
        .map_err(|_| format!("cannot find '{target}' in {url}"))?;
    git(Some(dir), &["checkout", "--quiet", "--detach", &commit])?;
    Ok(commit)
}

struct Resolver<'a> {
    root: &'a Package,
    lock: Vec<Locked>,
    update: bool,
    done: Vec<Resolved>,
    /// The chain of dependencies being resolved, for cycles.
    stack: Vec<String>,
    /// What packages from paths and git require from registries.
    wants: Vec<Want>,
}

impl Resolver<'_> {
    /// Finds the dependencies of `pkg` that come from paths and git, and
    /// theirs, and collects what they want from registries.
    fn deps_of(&mut self, pkg: &Package) -> Result<(), String> {
        let pkg_root = &pkg.root;
        for dep in &pkg.manifest.dependencies {
            if let Some(i) = self.stack.iter().position(|n| *n == dep.name) {
                let mut cycle = self.stack[i..].to_vec();
                cycle.push(dep.name.clone());
                return Err(format!("dependency cycle: {}", cycle.join(" -> ")));
            }
            let (dir, source) = match &dep.source {
                Source::Registry(name) => {
                    self.wants.push(Want {
                        name: dep.name.clone(),
                        registry: pkg
                            .registry(name.as_deref(), Some(self.root))
                            .map_err(|e| format!("dependency '{}': {e}", dep.name))?,
                        req: dep.version.clone().expect("a registry dependency has a version"),
                        by: pkg.manifest.name.clone(),
                    });
                    continue;
                }
                Source::Path(p) => {
                    let dir = pkg_root.join(p);
                    let dir = dir
                        .canonicalize()
                        .map_err(|e| format!("dependency '{}': cannot find '{}': {e}", dep.name, dir.display()))?;
                    let base = self.root.root.canonicalize().unwrap_or_else(|_| self.root.root.clone());
                    let source = format!("path+{}", relative(&base, &dir));
                    (dir, source)
                }
                Source::Git { url, .. } => {
                    (self.root.build_dir().join("checkouts").join(&dep.name), format!("git+{url}"))
                }
            };
            if let Some(d) = self.done.iter().find(|d| d.name == dep.name) {
                if d.source != source {
                    return Err(format!(
                        "dependency '{}' comes from two places: {} and {}",
                        dep.name, d.source, source
                    ));
                }
                check_version(dep, &d.package)?;
                continue;
            }
            let rev = match &dep.source {
                Source::Git { url, rev } => {
                    let locked = self
                        .lock
                        .iter()
                        .find(|l| !self.update && l.name == dep.name && l.source == source)
                        .and_then(|l| l.rev.clone());
                    Some(
                        checkout(url, &dir, rev, locked.as_deref())
                            .map_err(|e| format!("dependency '{}': {e}", dep.name))?,
                    )
                }
                Source::Path(_) | Source::Registry(_) => None,
            };
            let package = load_dependency(&dep.name, &dir)?;
            check_version(dep, &package)?;
            self.stack.push(dep.name.clone());
            self.deps_of(&package)?;
            self.stack.pop();
            self.done.push(Resolved { name: dep.name.clone(), source, rev, entry: None, package });
        }
        Ok(())
    }
}

/// Loads the package `name` from `dir`, and checks that it is a library
/// of that name.
fn load_dependency(name: &str, dir: &Path) -> Result<Package, String> {
    let package = Package::load(dir).map_err(|e| format!("dependency '{name}': {e}"))?;
    if package.manifest.name != name {
        return Err(format!("dependency '{name}' is the package '{}' (in {})", package.manifest.name, dir.display()));
    }
    if let Some(main) = package.sources.iter().find(|p| p.file_name().is_some_and(|n| n == "main.swift")) {
        return Err(format!("dependency '{name}' is not a library: it has {}", main.display()));
    }
    Ok(package)
}

/// Checks the `version` of a path dependency.
fn check_version(dep: &Dependency, package: &Package) -> Result<(), String> {
    let actual = &package.manifest.version;
    match &dep.version {
        Some(req) if !Version::parse(actual).is_some_and(|v| req.matches(&v)) => Err(format!(
            "dependency '{}' must have version {req}, but '{}' has {actual}",
            dep.name,
            package.root.display()
        )),
        _ => Ok(()),
    }
}

impl Resolver<'_> {
    /// Chooses, downloads and loads the packages from registries.
    fn add_registry_packages(&mut self) -> Result<(), String> {
        let base = self.root.root.canonicalize().unwrap_or_else(|_| self.root.root.clone());
        let source = |r: &Registry| match r {
            Registry::Dir(d) => format!("registry+{}", relative(&base, d)),
            Registry::Url(u) => format!("registry+{u}"),
        };
        let mut local: HashMap<String, Option<Version>> =
            self.done.iter().map(|d| (d.name.clone(), Version::parse(&d.package.manifest.version))).collect();
        local.insert(self.root.manifest.name.clone(), Version::parse(&self.root.manifest.version));
        let lock = if self.update { &[][..] } else { &self.lock[..] };
        let locked = |name: &str, r: &Registry| {
            lock.iter().find(|l| l.name == name && l.source == source(r)).and_then(Locked::entry)
        };
        let locked_version = |name: &str, r: &Registry| locked(name, r).map(|e| e.version);
        // The lock file has everything unless a requirement changed, and
        // then nothing needs the registry's index.
        let from_lock = |name: &str, r: &Registry| Ok(locked(name, r).into_iter().collect());
        let from_index = |name: &str, r: &Registry| r.versions(name);
        let picks = match Solver::new(&from_lock, &locked_version, &local).solve(self.wants.clone()) {
            Ok(picks) => picks,
            Err(_) => Solver::new(&from_index, &locked_version, &local).solve(self.wants.clone())?,
        };
        let parent = self.root.build_dir().join("registry");
        for p in picks {
            let (name, entry) = (p.name, p.entry);
            if let Some(l) = locked(&name, &p.registry).filter(|l| l.version == entry.version)
                && l.checksum != entry.checksum
            {
                return Err(format!(
                    "'{name}' {} in {} is not the one in {LOCKFILE}: its checksum changed from {} to {}",
                    entry.version, p.registry, l.checksum, entry.checksum
                ));
            }
            let dir = p.registry.fetch(&name, &entry.version, &entry.checksum, &parent)?;
            let package = load_dependency(&name, &dir)?;
            // Versions were chosen by what the index says of the package.
            let m = &package.manifest;
            let same = m.version == entry.version.to_string()
                && m.dependencies.len() == entry.dependencies.len()
                && m.dependencies.iter().zip(&entry.dependencies).all(|(d, (n, r))| {
                    d.name == *n && d.source == Source::Registry(None) && d.version.as_ref() == Some(r)
                });
            if !same {
                return Err(format!(
                    "'{name}' {} from {} has a manifest that differs from the registry's index",
                    entry.version, p.registry
                ));
            }
            self.done.push(Resolved { name, source: source(&p.registry), rev: None, entry: Some(entry), package });
        }
        Ok(())
    }
}

/// Orders the packages so that each comes after its dependencies.
fn in_order(root: &Package, mut left: Vec<Resolved>) -> Result<Vec<Resolved>, String> {
    fn visit(
        pkg: &Package,
        stack: &mut Vec<String>,
        left: &mut Vec<Resolved>,
        out: &mut Vec<Resolved>,
    ) -> Result<(), String> {
        for dep in &pkg.manifest.dependencies {
            if let Some(i) = stack.iter().position(|n| *n == dep.name) {
                let cycle = [&stack[i..], std::slice::from_ref(&dep.name)].concat();
                return Err(format!("dependency cycle: {}", cycle.join(" -> ")));
            }
            let Some(i) = left.iter().position(|d| d.name == dep.name) else { continue };
            let d = left.remove(i);
            stack.push(dep.name.clone());
            visit(&d.package, stack, left, out)?;
            stack.pop();
            out.push(d);
        }
        Ok(())
    }
    let mut out = Vec::new();
    visit(root, &mut vec![root.manifest.name.clone()], &mut left, &mut out)?;
    Ok(out)
}

impl Package {
    /// Finds and checks out the dependencies, every dependency before the
    /// ones that use it, and writes the lock file. Dependencies from git and
    /// registries use the commits and versions in the lock file unless
    /// `update` is set.
    pub fn resolve(&self, update: bool) -> Result<Vec<Resolved>, String> {
        let lock_path = self.root.join(LOCKFILE);
        let mut r = Resolver {
            root: self,
            lock: read_lock(&lock_path),
            update,
            done: Vec::new(),
            stack: Vec::new(),
            wants: Vec::new(),
        };
        r.stack.push(self.manifest.name.clone());
        r.deps_of(self)?;
        if !r.wants.is_empty() {
            r.add_registry_packages()?;
        }
        let done = in_order(self, r.done)?;
        // `my-lib` and `my_lib` are both the module `my_lib`.
        for (i, d) in done.iter().enumerate() {
            let others = done[..i].iter().map(|o| (&o.name, o.module())).chain([(&self.manifest.name, self.module())]);
            if let Some((other, _)) = others.into_iter().find(|(_, m)| *m == d.module()) {
                return Err(format!("the packages '{other}' and '{}' are both the module '{}'", d.name, d.module()));
            }
        }
        if !done.is_empty() || lock_path.exists() {
            write_lock(&lock_path, &done)?;
        }
        Ok(done)
    }

    /// Adds a dependency from a registry to the manifest: the newest
    /// version, or what `req` says. Returns the line it adds.
    pub fn add(&self, name: &str, req: Option<&str>, registry: Option<&str>) -> Result<String, String> {
        if !registry::is_package_name(name) {
            return Err(format!("invalid package name '{name}'"));
        }
        if self.manifest.dependencies.iter().any(|d| d.name == name) {
            return Err(format!("'{name}' is already a dependency; edit its line in {MANIFEST}"));
        }
        let req = match req {
            Some(r) => VersionReq::parse(r).ok_or_else(|| format!("invalid version '{r}'"))?.to_string(),
            None => {
                let from = self.registry(registry, None)?;
                let versions = from.versions(name)?;
                let usable = || versions.iter().rev().filter(|e| !e.yanked);
                let newest = usable().find(|e| !e.version.is_prerelease()).or_else(|| usable().next());
                let newest = newest.ok_or_else(|| format!("there is no package '{name}' in the registry {from}"))?;
                newest.version.to_string()
            }
        };
        let line = match registry {
            Some(r) => format!("{name} = {{ version = \"{req}\", registry = \"{r}\" }}"),
            None => format!("{name} = \"{req}\""),
        };
        let path = self.root.join(MANIFEST);
        let old = std::fs::read_to_string(&path).map_err(|e| format!("cannot read '{}': {e}", path.display()))?;
        let write =
            |text: &str| std::fs::write(&path, text).map_err(|e| format!("cannot write '{}': {e}", path.display()));
        write(&with_dependency(&old, &line))?;
        // The manifest stays as it was if the new dependency does not work.
        if let Err(e) = Package::load(&self.root).and_then(|p| p.resolve(false)) {
            write(&old)?;
            return Err(e);
        }
        Ok(line)
    }
}

/// The manifest `text` with `line` at the end of `[dependencies]`.
fn with_dependency(text: &str, line: &str) -> String {
    let mut lines: Vec<&str> = text.lines().collect();
    let header =
        |l: &str| strip_comment(l).trim().strip_prefix('[').map(|s| s.trim_end_matches(']').trim().to_string());
    match lines.iter().position(|l| header(l).as_deref() == Some("dependencies")) {
        Some(start) => {
            let end =
                lines[start + 1..].iter().position(|l| header(l).is_some()).map_or(lines.len(), |n| start + 1 + n);
            let last = (start..end).rev().find(|i| !lines[*i].trim().is_empty()).unwrap_or(start);
            lines.insert(last + 1, line);
        }
        None => lines.extend(["", "[dependencies]", line]),
    }
    lines.join("\n") + "\n"
}

/// Appends the `.swift` files under `dir` (skipping hidden directories
/// such as `.build`) to `out`.
pub fn collect_swift(dir: &Path, out: &mut Vec<PathBuf>) -> std::io::Result<()> {
    for entry in std::fs::read_dir(dir)? {
        let path = entry?.path();
        if path.is_dir() {
            if path.file_name().is_some_and(|n| n.to_string_lossy().starts_with('.')) {
                continue;
            }
            collect_swift(&path, out)?;
        } else if path.extension().is_some_and(|e| e == "swift") {
            out.push(path);
        }
    }
    Ok(())
}

/// Creates a new package named `name` in directory `dir`, which must not
/// exist yet (or be empty).
pub fn create(dir: &Path, name: &str) -> Result<(), String> {
    Manifest::parse(&format!("[package]\nname = \"{name}\"\n"))?;
    if dir.read_dir().is_ok_and(|mut d| d.next().is_some()) {
        return Err(format!("'{}' already exists and is not empty", dir.display()));
    }
    let write = |rel: &str, text: &str| {
        let p = dir.join(rel);
        std::fs::create_dir_all(p.parent().unwrap())
            .and_then(|_| std::fs::write(&p, text))
            .map_err(|e| format!("cannot write '{}': {e}", p.display()))
    };
    write(MANIFEST, &format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n"))?;
    write("Sources/main.swift", "print(greeting(for: \"world\"))\n")?;
    write(
        "Sources/greeting.swift",
        "func greeting(for name: String) -> String {\n    return \"Hello, \\(name)!\"\n}\n",
    )?;
    write(
        "Tests/greeting_tests.swift",
        &format!(
            "import Testing\n@testable import {}\n\n@Test func greetsByName() {{\n    #expect(greeting(for: \"Ann\") == \"Hello, Ann!\")\n}}\n",
            name.replace('-', "_")
        ),
    )?;
    write(".gitignore", "/.build\n")?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_manifest() {
        let m = Manifest::parse("# app\n[package]\nname = \"my-app\" # the name\nversion = \"1.2.0\"\n").unwrap();
        assert_eq!(
            m,
            Manifest {
                name: "my-app".into(),
                version: "1.2.0".into(),
                dependencies: vec![],
                link: vec![],
                registries: vec![]
            }
        );
        let m = Manifest::parse("[package]\nname = \"tls\"\nlink = [\"ssl\", \"crypto\"]\n").unwrap();
        assert_eq!(m.link, ["ssl", "crypto"]);
        assert!(Manifest::parse("[package]\nname = \"a\"\nlink = \"ssl\"\n").unwrap_err().contains("array of strings"));
        assert!(
            Manifest::parse("[package]\nname = \"a\"\nlink = [\"-lssl\"]\n").unwrap_err().contains("invalid library")
        );
        assert!(Manifest::parse("[package]\n").unwrap_err().contains("missing 'name'"));
        assert!(Manifest::parse("[deps]\n").unwrap_err().contains("unknown section"));
        assert!(Manifest::parse("[package]\nname = 3\n").unwrap_err().contains("must be a string"));
        assert!(Manifest::parse("[package]\nname = \"a b\"\n").unwrap_err().contains("invalid package name"));
    }

    #[test]
    fn relative_paths() {
        assert_eq!(relative(Path::new("/a/b/app"), Path::new("/a/b/lib")), "../lib");
        assert_eq!(relative(Path::new("/a/b"), Path::new("/a/b/vendor/x")), "vendor/x");
        assert_eq!(relative(Path::new("/a"), Path::new("/a")), ".");
    }

    #[test]
    fn parses_dependencies() {
        let m = Manifest::parse(
            "[package]\nname = \"app\"\n[dependencies]\nGeometry = { path = \"../Geometry\" }\n\
             Json = { git = \"https://example.com/json.git\", tag = \"v1.0\" } # pinned\nText = { git = \"/srv/text\" }\n",
        )
        .unwrap();
        assert_eq!(
            m.dependencies,
            vec![
                Dependency { name: "Geometry".into(), source: Source::Path("../Geometry".into()), version: None },
                Dependency {
                    name: "Json".into(),
                    source: Source::Git { url: "https://example.com/json.git".into(), rev: GitRev::Tag("v1.0".into()) },
                    version: None
                },
                Dependency {
                    name: "Text".into(),
                    source: Source::Git { url: "/srv/text".into(), rev: GitRev::Default },
                    version: None
                },
            ]
        );
        let err =
            |deps: &str| Manifest::parse(&format!("[package]\nname = \"a\"\n[dependencies]\n{deps}")).unwrap_err();
        assert!(err("X = { tag = \"1.0\" }\n").contains("needs a source"));
        assert!(err("X = { version = \"1.0\", tag = \"1.0\" }\n").contains("needs a source"));
        assert!(err("X = { path = \"a\", registry = \"b\" }\n").contains("needs a source"));
        assert!(err("X = { git = \"a\", version = \"1\" }\n").contains("use rev, tag or branch"));
        assert!(err("X = \"1.x\"\n").contains("invalid version '1.x'"));
        assert!(err("X = { path = \"a\", git = \"b\" }\n").contains("needs a source"));
        assert!(err("X = { git = \"b\", tag = \"t\", rev = \"r\" }\n").contains("only one of"));
        assert!(err("X = { path = \"a\", checksum = \"1\" }\n").contains("unknown key 'checksum'"));
        assert!(err("X = { path = \"a\" }\nX = { path = \"b\" }\n").contains("duplicate dependency"));
    }

    #[test]
    fn parses_registry_dependencies() {
        let m = Manifest::parse(
            "[package]\nname = \"app\"\n[registries]\ndefault = \"https://a.example\"\nwork = \"../r\"\n\
             [dependencies]\nJson = \"1.2\"\nText = { version = \">=1, <3\", registry = \"work\" }\n\
             Net = { path = \"../Net\", version = \"0.1\" }\n",
        )
        .unwrap();
        assert_eq!(m.registries[1], ("work".into(), "../r".into()));
        let dep = |name: &str, source: Source, req: &str| Dependency {
            name: name.into(),
            source,
            version: VersionReq::parse(req),
        };
        assert_eq!(
            m.dependencies,
            [
                dep("Json", Source::Registry(None), "1.2"),
                dep("Text", Source::Registry(Some("work".into())), ">=1, <3"),
                dep("Net", Source::Path("../Net".into()), "0.1"),
            ]
        );
    }

    #[test]
    fn adds_a_dependency_line() {
        let add = |text: &str| with_dependency(text, "X = \"1\"");
        assert_eq!(add("[package]\nname = \"a\"\n"), "[package]\nname = \"a\"\n\n[dependencies]\nX = \"1\"\n");
        assert_eq!(
            add("[dependencies] # d\nA = \"1\"\n\n[package]\nname = \"a\"\n"),
            "[dependencies] # d\nA = \"1\"\nX = \"1\"\n\n[package]\nname = \"a\"\n"
        );
    }
}
