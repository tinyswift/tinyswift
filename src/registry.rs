//! Package registries: published packages, by name and version.
//!
//! A registry is a directory of static files, used from disk or served by
//! any web server:
//!
//! ```text
//! index/<Name>                          one line of JSON per version
//! packages/<Name>/<Name>-<version>.tar  its sources and manifest
//! ```
//!
//! An index line has the version's requirements on other packages and the
//! SHA-256 of its archive, so versions are chosen from the index alone and
//! every archive is checked before it is used. `tinyswift publish` adds a
//! version to a registry in a directory; a published version never changes.

use std::cell::RefCell;
use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::rc::Rc;

use crate::json::Json;
use crate::package::{MANIFEST, Manifest, Package, Source};
use crate::semver::{Version, VersionReq};
use crate::{sha256, tar};

/// The environment variable with the default registry, for packages whose
/// manifest names none.
pub const REGISTRY_ENV: &str = "TINYSWIFT_REGISTRY";

/// The version of the index's format. Lines of a later format are left to
/// later compilers.
const FORMAT: i64 = 1;

/// The largest index file or archive accepted, in bytes.
const MAX_SIZE: usize = 64 << 20;

#[derive(Clone, Debug, PartialEq)]
pub enum Registry {
    Dir(PathBuf),
    /// Without a `/` at the end.
    Url(String),
}

impl Registry {
    /// A registry from a manifest, an option or the environment: an
    /// `https` URL, or a directory relative to `base`. Plain `http` is for
    /// this machine only, since nothing else vouches for the index.
    pub fn parse(text: &str, base: &Path) -> Result<Registry, String> {
        let Some((scheme, rest)) = text.split_once("://") else {
            let dir = base.join(text);
            return match dir.canonicalize() {
                Ok(d) if d.is_dir() => Ok(Registry::Dir(d)),
                _ => Err(format!("there is no registry directory '{}'", dir.display())),
            };
        };
        let host = rest.split('/').next().unwrap_or_default();
        let name = if host.starts_with('[') {
            host.split_inclusive(']').next().unwrap_or_default()
        } else {
            host.split(':').next().unwrap_or_default()
        };
        if name.is_empty()
            || host.contains('@')
            || text.contains(['?', '#', '\\'])
            || text.contains(char::is_whitespace)
        {
            return Err(format!("invalid registry URL '{text}'"));
        }
        match scheme {
            "https" => {}
            "http" if matches!(name, "localhost" | "127.0.0.1" | "[::1]") => {}
            "http" => return Err(format!("the registry '{text}' must use https")),
            _ => return Err(format!("the registry '{text}' must be an https URL or a directory")),
        }
        Ok(Registry::Url(text.trim_end_matches('/').to_string()))
    }

    /// The contents of a file of the registry; `None` if there is no such
    /// file.
    fn read(&self, path: &str) -> Result<Option<Vec<u8>>, String> {
        let data = match self {
            Registry::Dir(dir) => {
                let p = dir.join(path);
                match std::fs::read(&p) {
                    Ok(data) => Some(data),
                    Err(e) if e.kind() == std::io::ErrorKind::NotFound => None,
                    Err(e) => return Err(format!("cannot read '{}': {e}", p.display())),
                }
            }
            Registry::Url(url) => download(&format!("{url}/{path}"))?,
        };
        if data.as_ref().is_some_and(|d| d.len() > MAX_SIZE) {
            return Err(format!("'{path}' in the registry is too large"));
        }
        Ok(data)
    }

    /// The published versions of `name`, oldest first; none for a package
    /// that is not in the registry.
    pub fn versions(&self, name: &str) -> Result<Vec<Entry>, String> {
        let Some(data) = self.read(&format!("index/{name}"))? else { return Ok(Vec::new()) };
        parse_index(name, &String::from_utf8_lossy(&data))
            .map_err(|e| format!("the registry {self} has a damaged index for '{name}': {e}"))
    }

    /// The files of a version, after checking the archive's checksum.
    fn files(&self, name: &str, version: &Version, checksum: &str) -> Result<Vec<tar::File>, String> {
        let path = archive_path(name, version);
        let data = self.read(&path)?.ok_or_else(|| format!("the registry {self} has no file '{path}'"))?;
        let actual = sha256::hex(&data);
        if actual != checksum {
            return Err(format!(
                "the archive of '{name}' {version} from {self} has the checksum {actual}, not {checksum} as expected"
            ));
        }
        tar::unpack(&data).map_err(|e| format!("'{name}' {version} from {self}: {e}"))
    }

    /// Puts the sources of a version under `parent`, unless they are there
    /// already, and returns their directory.
    pub fn fetch(&self, name: &str, version: &Version, checksum: &str, parent: &Path) -> Result<PathBuf, String> {
        let dir = parent.join(format!("{name}-{version}"));
        let marker = dir.join(".checksum");
        let present = || std::fs::read_to_string(&marker).is_ok_and(|c| c == checksum);
        if present() {
            return Ok(dir);
        }
        let files = self.files(name, version, checksum)?;
        let io = |e: std::io::Error| format!("cannot write '{}': {e}", dir.display());
        // Unpacked beside it and then renamed, so that a build never sees
        // half a package.
        let new = parent.join(format!(".new-{name}-{version}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&new);
        std::fs::create_dir_all(&new).map_err(io)?;
        let unpacked = tar::write(&files, &new)
            .and_then(|_| std::fs::write(new.join(".checksum"), checksum).map_err(io))
            .and_then(|_| {
                if dir.exists() && !present() {
                    std::fs::remove_dir_all(&dir).map_err(io)?;
                }
                // Another process may have put the same package there.
                std::fs::rename(&new, &dir).or_else(|e| if present() { Ok(()) } else { Err(io(e)) })
            });
        let _ = std::fs::remove_dir_all(&new);
        unpacked.map(|_| dir)
    }
}

impl std::fmt::Display for Registry {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            Registry::Dir(d) => write!(f, "{}", d.display()),
            Registry::Url(u) => f.write_str(u),
        }
    }
}

/// Downloads a file with `curl`; `None` if the server has no such file.
fn download(url: &str) -> Result<Option<Vec<u8>>, String> {
    let mut cmd = std::process::Command::new("curl");
    cmd.args(["--silent", "--show-error", "--location", "--globoff", "--connect-timeout", "20"]);
    cmd.args(["--max-filesize", &MAX_SIZE.to_string(), "--write-out", "\n%{http_code}"]);
    if url.starts_with("https:") {
        cmd.args(["--proto", "=https"]);
    } else {
        cmd.args(["--proto", "=http,https", "--noproxy", "*"]);
    }
    let out = cmd.args(["--url", url]).output().map_err(|e| format!("cannot run curl: {e}"))?;
    if !out.status.success() {
        return Err(format!("cannot download {url}: {}", String::from_utf8_lossy(&out.stderr).trim()));
    }
    let mut data = out.stdout;
    let line = data.iter().rposition(|b| *b == b'\n').unwrap_or(0);
    let status = String::from_utf8_lossy(&data[line..]).trim().to_string();
    data.truncate(line);
    match status.as_str() {
        "200" => Ok(Some(data)),
        "404" | "410" => Ok(None),
        _ => Err(format!("cannot download {url}: HTTP status {status}")),
    }
}

fn archive_path(name: &str, version: &Version) -> String {
    format!("packages/{name}/{name}-{version}.tar")
}

/// A published version of a package: a line of the index.
#[derive(Clone, Debug, PartialEq)]
pub struct Entry {
    pub version: Version,
    /// The SHA-256 of the archive.
    pub checksum: String,
    /// Its requirements on packages of the same registry.
    pub dependencies: Vec<(String, VersionReq)>,
    /// Withdrawn: used only by packages that have it in their lock file.
    pub yanked: bool,
}

pub fn is_checksum(s: &str) -> bool {
    s.len() == 64 && s.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f'))
}

/// Whether `name` can be a package in a registry. It is a file name and
/// part of a URL there, and a module name.
pub fn is_package_name(name: &str) -> bool {
    name.starts_with(|c: char| c.is_ascii_alphabetic())
        && name.len() <= 64
        && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-')
}

impl Entry {
    fn to_json(&self, name: &str) -> Json {
        let deps = self
            .dependencies
            .iter()
            .map(|(n, r)| Json::obj(vec![("name", Json::str(n)), ("version", Json::str(r.to_string()))]));
        Json::obj(vec![
            ("format", Json::num(FORMAT as f64)),
            ("name", Json::str(name)),
            ("version", Json::str(self.version.to_string())),
            ("checksum", Json::str(&self.checksum)),
            ("dependencies", Json::Arr(deps.collect())),
            ("yanked", Json::Bool(self.yanked)),
        ])
    }

    fn from_json(name: &str, j: &Json) -> Option<Entry> {
        let text = |j: &Json, key: &str| j.get(key).and_then(Json::as_str).map(String::from);
        let dependencies = j
            .get("dependencies")?
            .as_array()?
            .iter()
            .map(|d| {
                let dep = text(d, "name").filter(|n| is_package_name(n))?;
                Some((dep, VersionReq::parse(&text(d, "version")?)?))
            })
            .collect::<Option<_>>()?;
        (text(j, "name")? == name).then_some(())?;
        Some(Entry {
            version: Version::parse(&text(j, "version")?)?,
            checksum: text(j, "checksum").filter(|c| is_checksum(c))?,
            dependencies,
            yanked: j.get("yanked") == Some(&Json::Bool(true)),
        })
    }
}

fn parse_index(name: &str, text: &str) -> Result<Vec<Entry>, String> {
    let mut out: Vec<Entry> = Vec::new();
    for (i, line) in text.lines().enumerate().filter(|(_, l)| !l.trim().is_empty()) {
        let j = Json::parse(line).map_err(|e| format!("line {}: {e}", i + 1))?;
        if j.get("format").and_then(Json::as_i64).is_none_or(|f| f > FORMAT) {
            continue;
        }
        let entry = Entry::from_json(name, &j).ok_or_else(|| format!("line {} is not valid", i + 1))?;
        if out.iter().any(|e| e.version == entry.version) {
            return Err(format!("version {} is there twice", entry.version));
        }
        out.push(entry);
    }
    out.sort_by(|a, b| a.version.cmp(&b.version));
    Ok(out)
}

// ---- Choosing versions ----

/// A requirement on a package of a registry.
#[derive(Clone, Debug)]
pub struct Want {
    pub name: String,
    pub registry: Registry,
    pub req: VersionReq,
    /// Who requires it, for messages.
    pub by: String,
}

/// The version chosen for a package.
#[derive(Clone, Debug)]
pub struct Pick {
    pub name: String,
    pub registry: Registry,
    pub entry: Entry,
}

/// Looks up the versions of a package, in an index or a lock file.
pub type Versions<'a> = dyn Fn(&str, &Registry) -> Result<Vec<Entry>, String> + 'a;

/// Chooses a version for every package in `wants` and everything they
/// need: one version per package, since all of them become one program.
/// Prefers the version `locked` gives, then the newest one.
pub struct Solver<'a> {
    pub versions: &'a Versions<'a>,
    pub locked: &'a dyn Fn(&str, &Registry) -> Option<Version>,
    /// Packages from elsewhere (a path or git), which stand in for the
    /// registry's.
    pub local: &'a HashMap<String, Option<Version>>,
    known: RefCell<HashMap<String, Rc<Vec<Entry>>>>,
    /// The first reason some choice failed, and the choices tried.
    conflict: RefCell<Option<String>>,
    steps: RefCell<usize>,
}

/// Choices to try before giving up on requirements that keep conflicting.
const MAX_STEPS: usize = 20_000;

impl<'a> Solver<'a> {
    pub fn new(
        versions: &'a Versions<'a>,
        locked: &'a dyn Fn(&str, &Registry) -> Option<Version>,
        local: &'a HashMap<String, Option<Version>>,
    ) -> Solver<'a> {
        let (known, conflict, steps) = Default::default();
        Solver { versions, locked, local, known, conflict, steps }
    }

    pub fn solve(&self, wants: Vec<Want>) -> Result<Vec<Pick>, String> {
        let mut all = Vec::new();
        self.add(&mut all, wants)?;
        let mut picks = BTreeMap::new();
        if self.search(&mut all, &mut picks)? {
            return Ok(picks.into_values().collect());
        }
        Err(self.conflict.take().unwrap_or_else(|| "no versions of the dependencies fit together".into()))
    }

    /// Adds requirements, leaving out those on local packages.
    fn add(&self, all: &mut Vec<Want>, wants: Vec<Want>) -> Result<(), String> {
        for w in wants {
            if let Some(version) = self.local.get(&w.name) {
                match version {
                    Some(v) if w.req.matches(v) => continue,
                    Some(v) => {
                        return Err(format!("{} requires '{}' {}, but its version here is {v}", w.by, w.name, w.req));
                    }
                    None => {
                        return Err(format!(
                            "{} requires '{}' {}, but it has no such version here",
                            w.by, w.name, w.req
                        ));
                    }
                }
            }
            if let Some(o) = all.iter().find(|o| o.name == w.name && o.registry != w.registry) {
                return Err(format!(
                    "dependency '{}' comes from two places: {} and {}",
                    w.name, o.registry, w.registry
                ));
            }
            all.push(w);
        }
        Ok(())
    }

    fn known(&self, name: &str, registry: &Registry) -> Result<Rc<Vec<Entry>>, String> {
        if let Some(v) = self.known.borrow().get(name) {
            return Ok(v.clone());
        }
        let v = Rc::new((self.versions)(name, registry)?);
        self.known.borrow_mut().insert(name.to_string(), v.clone());
        Ok(v)
    }

    /// The versions that meet every requirement on `name`, best first.
    fn candidates(&self, all: &[Want], name: &str, registry: &Registry) -> Result<Vec<Entry>, String> {
        let locked = (self.locked)(name, registry);
        let mut out: Vec<Entry> = self
            .known(name, registry)?
            .iter()
            .filter(|e| !e.yanked || Some(&e.version) == locked.as_ref())
            .filter(|e| all.iter().filter(|w| w.name == name).all(|w| w.req.matches(&e.version)))
            .cloned()
            .collect();
        out.sort_by(|a, b| {
            let key = |e: &Entry| (Some(&e.version) == locked.as_ref(), e.version.clone());
            key(b).cmp(&key(a))
        });
        Ok(out)
    }

    fn search(&self, all: &mut Vec<Want>, picks: &mut BTreeMap<String, Pick>) -> Result<bool, String> {
        *self.steps.borrow_mut() += 1;
        if *self.steps.borrow() > MAX_STEPS {
            let why = self.conflict.take().map(|c| format!("; for one: {c}")).unwrap_or_default();
            return Err(format!("gave up looking for versions of the dependencies that fit together{why}"));
        }
        // The package with the fewest choices goes first.
        let mut next: Option<(Want, Vec<Entry>)> = None;
        let mut seen: Vec<&str> = Vec::new();
        for w in all.iter() {
            if picks.contains_key(&w.name) || seen.contains(&w.name.as_str()) {
                continue;
            }
            seen.push(&w.name);
            let c = self.candidates(all, &w.name, &w.registry)?;
            if next.as_ref().is_none_or(|(_, best)| c.len() < best.len()) {
                next = Some((w.clone(), c));
            }
        }
        let Some((want, candidates)) = next else { return Ok(true) };
        if candidates.is_empty() {
            self.note(all, &want.name, &want.registry)?;
            return Ok(false);
        }
        for entry in candidates {
            let by = format!("{} {}", want.name, entry.version);
            let deps = entry.dependencies.iter().map(|(name, req)| Want {
                name: name.clone(),
                registry: want.registry.clone(),
                req: req.clone(),
                by: by.clone(),
            });
            let before = all.len();
            if let Err(e) = self.add(all, deps.collect()) {
                self.conflict.borrow_mut().get_or_insert(e);
                all.truncate(before);
                continue;
            }
            picks.insert(want.name.clone(), Pick { name: want.name.clone(), registry: want.registry.clone(), entry });
            // A new requirement on a package already chosen.
            let broken = all[before..]
                .iter()
                .find(|w| picks.get(&w.name).is_some_and(|p| !w.req.matches(&p.entry.version)))
                .map(|w| w.name.clone());
            match broken {
                Some(name) => self.note(all, &name, &want.registry)?,
                None if self.search(all, picks)? => return Ok(true),
                None => {}
            }
            picks.remove(&want.name);
            all.truncate(before);
        }
        Ok(false)
    }

    /// Records why no version of `name` fits, if it is the first conflict.
    fn note(&self, all: &[Want], name: &str, registry: &Registry) -> Result<(), String> {
        if self.conflict.borrow().is_some() {
            return Ok(());
        }
        let known = self.known(name, registry)?;
        let msg = if known.is_empty() {
            let by = all.iter().find(|w| w.name == name).map(|w| w.by.as_str()).unwrap_or_default();
            format!("there is no package '{name}' in the registry {registry} ({by} requires it)")
        } else {
            let wants: Vec<String> =
                all.iter().filter(|w| w.name == name).map(|w| format!("{} requires {}", w.by, w.req)).collect();
            let versions: Vec<String> = known
                .iter()
                .rev()
                .take(8)
                .map(|e| format!("{}{}", e.version, if e.yanked { " (yanked)" } else { "" }))
                .collect();
            let more = if known.len() > 8 { ", ..." } else { "" };
            format!("no version of '{name}' fits: {}; it has {}{more}", wants.join(", "), versions.join(", "))
        };
        *self.conflict.borrow_mut() = Some(msg);
        Ok(())
    }
}

// ---- Publishing ----

/// A package ready to be published.
pub struct Release {
    pub name: String,
    pub files: Vec<tar::File>,
    archive: Vec<u8>,
    entry: Entry,
}

/// Files published besides the sources and the manifest, if present.
const EXTRA_FILES: [&str; 5] = ["README.md", "LICENSE", "LICENSE.md", "LICENSE.txt", "NOTICE"];

impl Release {
    pub fn new(pkg: &Package, registry: &Registry) -> Result<Release, String> {
        let m = &pkg.manifest;
        if !is_package_name(&m.name) {
            return Err(format!(
                "'{}' cannot be published: a name starts with a letter and has at most 64 characters",
                m.name
            ));
        }
        let version = Version::parse(&m.version)
            .ok_or_else(|| format!("the version '{}' in {MANIFEST} must have the form 1.2.3", m.version))?;
        if let Some(main) = pkg.sources.iter().find(|p| p.file_name().is_some_and(|n| n == "main.swift")) {
            return Err(format!("only libraries can be published, and this package has {}", main.display()));
        }
        let mut dependencies = Vec::new();
        for d in &m.dependencies {
            let Some(req) = &d.version else {
                return Err(format!(
                    "dependency '{}' needs a version to be published, such as {{ path = \"...\", version = \"1.0\" }}",
                    d.name
                ));
            };
            if let Source::Registry(r) = &d.source {
                let from = pkg.registry(r.as_deref(), None)?;
                if from != *registry {
                    return Err(format!("dependency '{}' is from another registry ({from})", d.name));
                }
            }
            dependencies.push((d.name.clone(), req.clone()));
        }
        // The manifest names no paths or registries: they mean nothing to
        // the package's users.
        let mut files = vec![(MANIFEST.to_string(), published_manifest(m, &version, &dependencies).into_bytes())];
        let extra = EXTRA_FILES.iter().map(|f| pkg.root.join(f)).filter(|p| p.is_file());
        for p in extra.chain(pkg.sources.iter().cloned()) {
            let data = std::fs::read(&p).map_err(|e| format!("cannot read '{}': {e}", p.display()))?;
            let rel = p.strip_prefix(&pkg.root).unwrap_or(&p);
            let parts: Vec<_> = rel.components().map(|c| c.as_os_str().to_string_lossy()).collect();
            files.push((parts.join("/"), data));
        }
        files[1..].sort();
        let archive = tar::pack(&files)?;
        if archive.len() > MAX_SIZE {
            return Err("the package is too large to publish".into());
        }
        let entry = Entry { version, checksum: sha256::hex(&archive), dependencies, yanked: false };
        Ok(Release { name: m.name.clone(), files, archive, entry })
    }

    pub fn version(&self) -> &Version {
        &self.entry.version
    }

    pub fn checksum(&self) -> &str {
        &self.entry.checksum
    }

    /// Whether the registry can take this version.
    pub fn check_new(&self, registry: &Registry) -> Result<(), String> {
        let Registry::Dir(dir) = registry else { return Err(read_only(registry)) };
        // `Json` and `json` are one file on some systems, and `a-b` and
        // `a_b` one module.
        let canonical = |n: &str| n.to_ascii_lowercase().replace('-', "_");
        for e in std::fs::read_dir(dir.join("index")).into_iter().flatten().flatten() {
            let other = e.file_name().to_string_lossy().to_string();
            if other != self.name && canonical(&other) == canonical(&self.name) {
                return Err(format!("the name '{}' is too close to the package '{other}' in {registry}", self.name));
            }
        }
        if registry.versions(&self.name)?.iter().any(|e| e.version == self.entry.version) {
            return Err(format!(
                "'{}' {} is already in {registry}, and a published version never changes; raise the version in {MANIFEST}",
                self.name, self.entry.version
            ));
        }
        Ok(())
    }

    /// Adds the version to the registry.
    pub fn publish(&self, registry: &Registry) -> Result<(), String> {
        let Registry::Dir(dir) = registry else { return Err(read_only(registry)) };
        let _lock = lock(dir)?;
        self.check_new(registry)?;
        // The archive first: the index never names a missing one.
        replace(&dir.join(archive_path(&self.name, &self.entry.version)), &self.archive)?;
        edit_index(dir, &self.name, |lines| lines.push(self.entry.to_json(&self.name).to_string()))
    }
}

fn read_only(registry: &Registry) -> String {
    format!("{registry} is read-only over the network; give the directory it is served from")
}

fn published_manifest(m: &Manifest, version: &Version, deps: &[(String, VersionReq)]) -> String {
    let mut text = format!("[package]\nname = \"{}\"\nversion = \"{version}\"\n", m.name);
    if !m.link.is_empty() {
        let libs: Vec<String> = m.link.iter().map(|l| format!("\"{l}\"")).collect();
        text.push_str(&format!("link = [{}]\n", libs.join(", ")));
    }
    if !deps.is_empty() {
        text.push_str("\n[dependencies]\n");
        for (name, req) in deps {
            text.push_str(&format!("{name} = \"{req}\"\n"));
        }
    }
    text
}

/// Withdraws a version from new uses (or, with `yanked` false, takes that
/// back). Packages that have it in their lock file keep it.
pub fn yank(registry: &Registry, name: &str, version: &Version, yanked: bool) -> Result<(), String> {
    let Registry::Dir(dir) = registry else { return Err(read_only(registry)) };
    let _lock = lock(dir)?;
    let mut entry = registry
        .versions(name)?
        .into_iter()
        .find(|e| e.version == *version)
        .ok_or_else(|| format!("there is no '{name}' {version} in {registry}"))?;
    entry.yanked = yanked;
    let text = version.to_string();
    edit_index(dir, name, |lines| {
        for line in lines {
            let same = |j: Json| j.get("version").and_then(Json::as_str) == Some(&text);
            if Json::parse(line).is_ok_and(same) {
                *line = entry.to_json(name).to_string();
            }
        }
    })
}

/// Keeps other processes from changing the registry until dropped.
fn lock(dir: &Path) -> Result<std::fs::File, String> {
    let path = dir.join(".lock");
    let open = std::fs::OpenOptions::new().create(true).append(true).open(&path);
    open.and_then(|f| f.lock().map(|_| f)).map_err(|e| format!("cannot lock '{}': {e}", path.display()))
}

fn edit_index(dir: &Path, name: &str, edit: impl FnOnce(&mut Vec<String>)) -> Result<(), String> {
    let path = dir.join("index").join(name);
    let mut lines: Vec<String> = match std::fs::read_to_string(&path) {
        Ok(t) => t.lines().map(String::from).collect(),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Vec::new(),
        Err(e) => return Err(format!("cannot read '{}': {e}", path.display())),
    };
    edit(&mut lines);
    replace(&path, (lines.join("\n") + "\n").as_bytes())
}

/// Writes a file so that readers see the old contents or the new ones.
fn replace(path: &Path, data: &[u8]) -> Result<(), String> {
    let new = path.with_file_name(format!(".new-{}", std::process::id()));
    std::fs::create_dir_all(path.parent().unwrap_or(path))
        .and_then(|_| std::fs::write(&new, data))
        .and_then(|_| std::fs::rename(&new, path))
        .map_err(|e| format!("cannot write '{}': {e}", path.display()))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn entry(version: &str, deps: &[(&str, &str)]) -> Entry {
        Entry {
            version: Version::parse(version).unwrap(),
            checksum: "0".repeat(64),
            dependencies: deps.iter().map(|(n, r)| (n.to_string(), VersionReq::parse(r).unwrap())).collect(),
            yanked: version == "6.6.6",
        }
    }

    /// Solves `wants` against `index`; the picks as `A 1.0.0, B 2.0.0`.
    fn solve(
        index: &[(&str, Vec<Entry>)],
        wants: &[(&str, &str)],
        locked: &[(&str, &str)],
        local: &[(&str, &str)],
    ) -> Result<String, String> {
        let registry = Registry::Url("https://r.example".into());
        let versions =
            |n: &str, _: &Registry| Ok(index.iter().find(|(m, _)| *m == n).map(|(_, e)| e.clone()).unwrap_or_default());
        let lock =
            |n: &str, _: &Registry| locked.iter().find(|(m, _)| *m == n).map(|(_, v)| Version::parse(v).unwrap());
        let local = local.iter().map(|(n, v)| (n.to_string(), Version::parse(v))).collect();
        let wants = wants.iter().map(|(n, r)| Want {
            name: n.to_string(),
            registry: registry.clone(),
            req: VersionReq::parse(r).unwrap(),
            by: "app".into(),
        });
        let picks = Solver::new(&versions, &lock, &local).solve(wants.collect())?;
        Ok(picks.iter().map(|p| format!("{} {}", p.name, p.entry.version)).collect::<Vec<_>>().join(", "))
    }

    #[test]
    fn chooses_versions() {
        let index = [
            ("A", vec![entry("1.0.0", &[("C", "1")]), entry("1.1.0", &[("C", "2")]), entry("6.6.6", &[])]),
            ("B", vec![entry("1.0.0", &[("C", "1.1")])]),
            ("C", vec![entry("1.0.0", &[]), entry("1.1.0", &[]), entry("1.2.0", &[]), entry("2.0.0", &[])]),
        ];
        assert_eq!(solve(&index, &[("A", "1")], &[], &[]).unwrap(), "A 1.1.0, C 2.0.0");
        // The newest A needs a C that B cannot use, so an older A it is.
        assert_eq!(solve(&index, &[("A", "1"), ("B", "1")], &[], &[]).unwrap(), "A 1.0.0, B 1.0.0, C 1.2.0");
        // Locked versions stay while they fit.
        assert_eq!(solve(&index, &[("C", "1")], &[("C", "1.1.0")], &[]).unwrap(), "C 1.1.0");
        assert_eq!(solve(&index, &[("C", "1.2")], &[("C", "1.1.0")], &[]).unwrap(), "C 1.2.0");
        // Yanked versions only when locked.
        assert_eq!(solve(&index, &[("A", "*")], &[], &[]).unwrap(), "A 1.1.0, C 2.0.0");
        assert_eq!(solve(&index, &[("A", "*")], &[("A", "6.6.6")], &[]).unwrap(), "A 6.6.6");
        // A local package stands in for the registry's.
        assert_eq!(solve(&index, &[("B", "1")], &[], &[("C", "1.5.0")]).unwrap(), "B 1.0.0");
        assert_eq!(solve(&index, &[("A", "1")], &[], &[("C", "1.0.0")]).unwrap(), "A 1.0.0");
        let err = solve(&index, &[("B", "1")], &[], &[("C", "1.0.0")]).unwrap_err();
        assert_eq!(err, "B 1.0.0 requires 'C' 1.1, but its version here is 1.0.0");
    }

    #[test]
    fn explains_conflicts() {
        let index = [("A", vec![entry("1.0.0", &[("C", "1")])]), ("C", vec![entry("1.0.0", &[]), entry("2.0.0", &[])])];
        assert_eq!(
            solve(&index, &[("A", "1"), ("C", "2")], &[], &[]).unwrap_err(),
            "no version of 'C' fits: app requires 2, A 1.0.0 requires 1; it has 2.0.0, 1.0.0"
        );
        assert_eq!(
            solve(&index, &[("D", "1")], &[], &[]).unwrap_err(),
            "there is no package 'D' in the registry https://r.example (app requires it)"
        );
        // Requirements with very many ways to fail end in time.
        let names: Vec<String> = (0..12).map(|i| format!("P{i}")).collect();
        let mut big: Vec<(&str, Vec<Entry>)> = names
            .iter()
            .map(|n| (n.as_str(), (0..9).map(|v| entry(&format!("1.{v}.0"), &[("X", "1")])).collect()))
            .collect();
        big.push(("X", (0..10).map(|v| entry(&format!("1.{v}.0"), &[("Y", "1")])).collect()));
        big.push(("Y", (0..11).map(|v| entry(&format!("1.{v}.0"), &[("Z", "1")])).collect()));
        big.push(("Z", (0..12).map(|v| entry(&format!("1.{v}.0"), &[("P0", "2")])).collect()));
        let wants: Vec<(&str, &str)> = names.iter().map(|n| (n.as_str(), "1")).collect();
        assert!(solve(&big, &wants, &[], &[]).unwrap_err().contains("no version of 'P0' fits"));
    }

    #[test]
    fn reads_the_index() {
        let e = entry("1.2.0", &[("Net", ">=1.0, <3")]);
        let line = e.to_json("A").to_string();
        assert_eq!(parse_index("A", &line).unwrap(), [e]);
        assert!(parse_index("B", &line).unwrap_err().contains("line 1 is not valid"));
        assert!(parse_index("A", &format!("{line}\n{line}\n")).unwrap_err().contains("twice"));
        assert!(parse_index("A", &line.replace("000000", "../../")).is_err());
        assert!(parse_index("A", &line.replace("1.2.0", "../x")).is_err());
        assert!(parse_index("A", &line.replace("\"Net\"", "\"../x\"")).is_err());
        assert!(parse_index("A", "{\"format\":2,\"new\":1}\n").unwrap().is_empty());
    }

    #[test]
    fn registry_locations() {
        let parse = |s: &str| Registry::parse(s, Path::new("/"));
        assert_eq!(parse("https://a.example/r/").unwrap(), Registry::Url("https://a.example/r".into()));
        for ok in ["http://localhost:80", "http://127.0.0.1:8080/x", "http://[::1]:80"] {
            assert!(parse(ok).is_ok(), "{ok}");
        }
        for bad in [
            "http://a.example",
            "http://localhost@a.example",
            "http://localhost.a.example",
            "http://localhost:80@a.example/",
            "https://",
            "https://a.example/?x",
            "ftp://a.example",
            "/no/such/directory",
        ] {
            assert!(parse(bad).is_err(), "{bad}");
        }
    }
}
