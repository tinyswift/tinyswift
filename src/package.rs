//! Packages: a directory with a `tinyswift.toml` manifest and its sources
//! under `Sources/`, built as one module.

use std::path::{Path, PathBuf};

pub const MANIFEST: &str = "tinyswift.toml";

/// The parsed `tinyswift.toml`.
#[derive(Debug, PartialEq)]
pub struct Manifest {
    pub name: String,
    pub version: String,
}

impl Manifest {
    /// Parses the manifest. It is a small subset of TOML: `[package]` with
    /// string values `name` (required) and `version`.
    pub fn parse(text: &str) -> Result<Manifest, String> {
        let mut section = String::new();
        let (mut name, mut version) = (None, None);
        for (i, raw) in text.lines().enumerate() {
            let line = strip_comment(raw).trim();
            let at = |msg: &str| format!("{MANIFEST}:{}: {msg}", i + 1);
            if line.is_empty() {
                continue;
            }
            if let Some(s) = line.strip_prefix('[') {
                section = s.strip_suffix(']').ok_or_else(|| at("expected ']'"))?.trim().to_string();
                if section != "package" {
                    return Err(at(&format!("unknown section '[{section}]'")));
                }
                continue;
            }
            let (key, value) = line.split_once('=').ok_or_else(|| at("expected 'key = \"value\"'"))?;
            let (key, value) = (key.trim(), value.trim());
            if section != "package" {
                return Err(at(&format!("'{key}' must be in the [package] section")));
            }
            let value = value
                .strip_prefix('"')
                .and_then(|v| v.strip_suffix('"'))
                .filter(|v| !v.contains('"') && !v.contains('\\'))
                .ok_or_else(|| at(&format!("the value of '{key}' must be a string")))?
                .to_string();
            match key {
                "name" => name = Some(value),
                "version" => version = Some(value),
                _ => return Err(at(&format!("unknown key '{key}'"))),
            }
        }
        let name = name.ok_or_else(|| format!("{MANIFEST}: missing 'name' in [package]"))?;
        if name.is_empty() || !name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-') {
            return Err(format!("{MANIFEST}: invalid package name '{name}' (use letters, digits, '_' and '-')"));
        }
        Ok(Manifest { name, version: version.unwrap_or_else(|| "0.1.0".into()) })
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
        assert_eq!(m, Manifest { name: "my-app".into(), version: "1.2.0".into() });
        assert!(Manifest::parse("[package]\n").unwrap_err().contains("missing 'name'"));
        assert!(Manifest::parse("[deps]\n").unwrap_err().contains("unknown section"));
        assert!(Manifest::parse("[package]\nname = 3\n").unwrap_err().contains("must be a string"));
        assert!(Manifest::parse("[package]\nname = \"a b\"\n").unwrap_err().contains("invalid package name"));
    }
}
