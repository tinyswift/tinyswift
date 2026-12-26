//! Packages: a directory with a `tinyswift.toml` manifest and its sources
//! under `Sources/`, built as one module, and its dependencies: library
//! packages (no `main.swift`) from a path or a git repository, pinned in
//! `tinyswift.lock`. A dependency's sources are compiled together with the
//! package that uses it, and `import Name` names it.

use std::path::{Path, PathBuf};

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
}

/// An entry of `[dependencies]`.
#[derive(Clone, Debug, PartialEq)]
pub struct Dependency {
    pub name: String,
    pub source: Source,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Source {
    /// `{ path = "../lib" }`, relative to the package that declares it.
    Path(String),
    /// `{ git = "url" }` with an optional `rev`, `tag` or `branch`.
    Git { url: String, rev: GitRev },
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
    /// strings `link` (C libraries), and
    /// `[dependencies]` with an inline table per dependency.
    pub fn parse(text: &str) -> Result<Manifest, String> {
        let mut section = String::new();
        let (mut name, mut version) = (None, None);
        let mut dependencies: Vec<Dependency> = Vec::new();
        let mut link = Vec::new();
        for (i, raw) in text.lines().enumerate() {
            let line = strip_comment(raw).trim();
            let at = |msg: &str| format!("{MANIFEST}:{}: {msg}", i + 1);
            if line.is_empty() {
                continue;
            }
            if let Some(s) = line.strip_prefix('[') {
                section = s.strip_suffix(']').ok_or_else(|| at("expected ']'"))?.trim().to_string();
                if section != "package" && section != "dependencies" {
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
                    let needs = || {
                        at(&format!("dependency '{key}' needs a source: {{ path = \"...\" }} or {{ git = \"...\" }}"))
                    };
                    let table = inline_table(value).ok_or_else(needs)?;
                    let get = |k: &str| table.iter().find(|(n, _)| n == k).map(|(_, v)| v.clone());
                    if let Some((k, _)) =
                        table.iter().find(|(k, _)| !matches!(k.as_str(), "path" | "git" | "rev" | "tag" | "branch"))
                    {
                        return Err(at(&format!("unknown key '{k}' in dependency '{key}'")));
                    }
                    let revs = ["rev", "tag", "branch"].iter().filter(|k| get(k).is_some()).count();
                    let source = match (get("path"), get("git")) {
                        (Some(p), None) if revs == 0 => Source::Path(p),
                        (None, Some(url)) if revs <= 1 => {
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
                        (None, Some(_)) => {
                            return Err(at(&format!("dependency '{key}' may have only one of rev, tag and branch")));
                        }
                        _ => return Err(needs()),
                    };
                    dependencies.push(Dependency { name: key.to_string(), source });
                }
                _ => return Err(at(&format!("'{key}' must be in the [package] section"))),
            }
        }
        let name = name.ok_or_else(|| format!("{MANIFEST}: missing 'name' in [package]"))?;
        if !valid_name(&name) {
            return Err(format!("{MANIFEST}: invalid package name '{name}' (use letters, digits, '_' and '-')"));
        }
        Ok(Manifest { name, version: version.unwrap_or_else(|| "0.1.0".into()), dependencies, link })
    }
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

    /// Where build products go.
    pub fn build_dir(&self) -> PathBuf {
        self.root.join(".build")
    }
}

/// A dependency, found and checked out.
#[derive(Debug)]
pub struct Resolved {
    pub name: String,
    /// Where it comes from, as recorded in the lock file: `path+<dir>` or
    /// `git+<url>`.
    pub source: String,
    /// For a git dependency: the commit.
    pub rev: Option<String>,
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
}

fn read_lock(path: &Path) -> Vec<Locked> {
    let Ok(text) = std::fs::read_to_string(path) else { return Vec::new() };
    let mut out: Vec<Locked> = Vec::new();
    for line in text.lines().map(|l| strip_comment(l).trim()) {
        if line == "[[package]]" {
            out.push(Locked { name: String::new(), source: String::new(), rev: None });
            continue;
        }
        let (Some(last), Some((k, v))) = (out.last_mut(), line.split_once('=')) else { continue };
        let Some(v) = string_value(v.trim()) else { continue };
        match k.trim() {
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
        git(None, &["clone", "--quiet", url, &dir.to_string_lossy()])?;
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
}

impl Resolver<'_> {
    fn deps_of(&mut self, pkg_root: &Path, deps: &[Dependency]) -> Result<(), String> {
        for dep in deps {
            if let Some(i) = self.stack.iter().position(|n| *n == dep.name) {
                let mut cycle = self.stack[i..].to_vec();
                cycle.push(dep.name.clone());
                return Err(format!("dependency cycle: {}", cycle.join(" -> ")));
            }
            let (dir, source) = match &dep.source {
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
                Source::Path(_) => None,
            };
            let package = Package::load(&dir).map_err(|e| format!("dependency '{}': {e}", dep.name))?;
            if package.manifest.name != dep.name {
                return Err(format!(
                    "dependency '{}' is the package '{}' (in {})",
                    dep.name,
                    package.manifest.name,
                    dir.display()
                ));
            }
            if let Some(main) = package.sources.iter().find(|p| p.file_name().is_some_and(|n| n == "main.swift")) {
                return Err(format!("dependency '{}' is not a library: it has {}", dep.name, main.display()));
            }
            self.stack.push(dep.name.clone());
            let inner = package.manifest.dependencies.clone();
            self.deps_of(&dir, &inner)?;
            self.stack.pop();
            self.done.push(Resolved { name: dep.name.clone(), source, rev, package });
        }
        Ok(())
    }
}

impl Package {
    /// Finds and checks out the dependencies, every dependency before the
    /// ones that use it, and writes the lock file. Git dependencies use the
    /// commits in the lock file unless `update` is set.
    pub fn resolve(&self, update: bool) -> Result<Vec<Resolved>, String> {
        let lock_path = self.root.join(LOCKFILE);
        let mut r = Resolver { root: self, lock: read_lock(&lock_path), update, done: Vec::new(), stack: Vec::new() };
        r.stack.push(self.manifest.name.clone());
        r.deps_of(&self.root, &self.manifest.dependencies)?;
        if !r.done.is_empty() || lock_path.exists() {
            write_lock(&lock_path, &r.done)?;
        }
        Ok(r.done)
    }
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
        assert_eq!(m, Manifest { name: "my-app".into(), version: "1.2.0".into(), dependencies: vec![], link: vec![] });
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
                Dependency { name: "Geometry".into(), source: Source::Path("../Geometry".into()) },
                Dependency {
                    name: "Json".into(),
                    source: Source::Git { url: "https://example.com/json.git".into(), rev: GitRev::Tag("v1.0".into()) }
                },
                Dependency {
                    name: "Text".into(),
                    source: Source::Git { url: "/srv/text".into(), rev: GitRev::Default }
                },
            ]
        );
        let err =
            |deps: &str| Manifest::parse(&format!("[package]\nname = \"a\"\n[dependencies]\n{deps}")).unwrap_err();
        assert!(err("X = \"1.0\"\n").contains("needs a source"));
        assert!(err("X = { path = \"a\", git = \"b\" }\n").contains("needs a source"));
        assert!(err("X = { git = \"b\", tag = \"t\", rev = \"r\" }\n").contains("only one of"));
        assert!(err("X = { path = \"a\", version = \"1\" }\n").contains("unknown key 'version'"));
        assert!(err("X = { path = \"a\" }\nX = { path = \"b\" }\n").contains("duplicate dependency"));
    }
}
