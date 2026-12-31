//! Keeping the build cache small: what no build used for a week goes, and
//! the least recently used files go when all together are too large.

use std::path::Path;
use std::time::{Duration, SystemTime};

/// How long an unused file is kept.
const KEPT: Duration = Duration::from_secs(7 * 24 * 60 * 60);
/// How large the cache may get, in bytes, and how large what is kept of a
/// larger one is.
const LIMIT: u64 = 2 << 30;
const TARGET: u64 = 1 << 30;
/// How often the cache is looked through.
const EVERY: Duration = Duration::from_secs(60 * 60);
/// The file whose time says when that was.
const MARKER: &str = "tidied";

/// Notes that the cached file `path` was used.
pub fn used(path: &Path) {
    if let Ok(f) = std::fs::File::open(path) {
        let _ = f.set_modified(SystemTime::now());
    }
}

/// Removes what the cache in `dir` need not keep, unless that was done a
/// moment ago.
pub fn tidy(dir: &Path) {
    let marker = dir.join(MARKER);
    let last = std::fs::metadata(&marker).and_then(|m| m.modified());
    if last.is_ok_and(|t| t.elapsed().is_ok_and(|d| d < EVERY)) {
        return;
    }
    if std::fs::write(&marker, "").is_ok() {
        tidy_to(dir, SystemTime::now(), LIMIT, TARGET);
    }
}

fn tidy_to(dir: &Path, now: SystemTime, limit: u64, target: u64) {
    let mut files = Vec::new();
    for d in [dir, &dir.join("functions")] {
        for entry in std::fs::read_dir(d).into_iter().flatten().flatten() {
            // (The directory may be one that holds other files, too.)
            if !entry.file_name().to_str().is_some_and(is_cached) {
                continue;
            }
            let Ok(meta) = entry.metadata() else { continue };
            if let (true, Ok(time)) = (meta.is_file(), meta.modified()) {
                files.push((time, meta.len(), entry.path()));
            }
        }
    }
    files.sort();
    let mut size: u64 = files.iter().map(|f| f.1).sum();
    let most = if size > limit { target } else { limit };
    for (time, len, path) in files {
        let old = now.duration_since(time).is_ok_and(|d| d > KEPT);
        if !old && size <= most {
            break;
        }
        if std::fs::remove_file(path).is_ok() {
            size -= len;
        }
    }
}

/// Whether a file with this name is one of the cache: a hash, with an
/// extension for some.
fn is_cached(name: &str) -> bool {
    let (hash, kind) = name.split_once('.').unwrap_or((name, ""));
    let hex = |b: u8| b.is_ascii_digit() || (b'a'..=b'f').contains(&b);
    matches!(hash.len(), 16 | 32) && hash.bytes().all(hex) && (matches!(kind, "" | "ir") || kind.starts_with("tmp"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn old_and_surplus_files_go() {
        let dir = std::env::temp_dir().join(format!("tinyswift-tidy-{}", std::process::id()));
        std::fs::create_dir_all(dir.join("functions")).unwrap();
        let now = SystemTime::now();
        let make = |name: &str, hours: u64, len: usize| {
            let path = dir.join(name);
            std::fs::write(&path, vec![0; len]).unwrap();
            let f = std::fs::File::open(&path).unwrap();
            f.set_modified(now - Duration::from_secs(hours * 3600)).unwrap();
        };
        let hash = |c: char| c.to_string().repeat(32);
        make(&hash('a'), 200, 10);
        make(&hash('b'), 3, 40);
        make(&hash('c'), 2, 40);
        make("functions/00000000000000ff.ir", 1, 40);
        make("notes.txt", 900, 500);
        let left = || {
            let all = ["a", "b", "c"].map(|c| dir.join(c.repeat(32)).exists());
            (all, dir.join("functions/00000000000000ff.ir").exists(), dir.join("notes.txt").exists())
        };
        tidy_to(&dir, now, 200, 100);
        assert_eq!(left(), ([false, true, true], true, true));
        tidy_to(&dir, now, 100, 50);
        assert_eq!(left(), ([false, false, false], true, true));
        used(&dir.join("functions/00000000000000ff.ir"));
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
