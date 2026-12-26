//! Package archives: plain tar files (the POSIX ustar format) holding
//! regular files only. The same files always give the same bytes, so an
//! archive's checksum depends on nothing but its contents.

use std::path::Path;

const BLOCK: usize = 512;

/// A file in an archive: its path, with `/` separators, and its contents.
pub type File = (String, Vec<u8>);

/// Whether `path` stays inside the directory it is unpacked in, on every
/// system: relative, and without `..`, drive letters or backslashes.
fn is_safe(path: &str) -> bool {
    path.split('/').all(|part| !matches!(part, "" | "." | ".."))
        && !path.chars().any(|c| c.is_control() || matches!(c, '\\' | ':'))
}

/// The archive of `files`.
pub fn pack(files: &[File]) -> Result<Vec<u8>, String> {
    let mut out = Vec::new();
    for (path, data) in files {
        if !is_safe(path) {
            return Err(format!("cannot put '{path}' in a package archive"));
        }
        // A long path is split at a '/' into a prefix and a name.
        let (prefix, name) = if path.len() <= 100 {
            ("", path.as_str())
        } else {
            path.match_indices('/')
                .map(|(i, _)| (&path[..i], &path[i + 1..]))
                .find(|(p, n)| p.len() <= 155 && n.len() <= 100)
                .ok_or_else(|| format!("the path '{path}' is too long for a package archive"))?
        };
        let mut h = [0u8; BLOCK];
        h[..name.len()].copy_from_slice(name.as_bytes());
        h[100..108].copy_from_slice(b"0000644\0");
        h[108..116].copy_from_slice(b"0000000\0");
        h[116..124].copy_from_slice(b"0000000\0");
        h[124..136].copy_from_slice(format!("{:011o}\0", data.len()).as_bytes());
        h[136..148].copy_from_slice(b"00000000000\0");
        h[156] = b'0';
        h[257..265].copy_from_slice(b"ustar\x0000");
        h[345..345 + prefix.len()].copy_from_slice(prefix.as_bytes());
        let sum = format!("{:06o}\0 ", checksum(&h));
        h[148..156].copy_from_slice(sum.as_bytes());
        out.extend(h);
        out.extend(data);
        out.resize(out.len().next_multiple_of(BLOCK), 0);
    }
    out.resize(out.len() + 2 * BLOCK, 0);
    Ok(out)
}

/// The sum of a header's bytes, with the checksum field as spaces.
fn checksum(h: &[u8]) -> u64 {
    h.iter().enumerate().map(|(i, b)| if (148..156).contains(&i) { 32 } else { u64::from(*b) }).sum()
}

fn text(field: &[u8]) -> Option<&str> {
    let end = field.iter().position(|b| *b == 0).unwrap_or(field.len());
    std::str::from_utf8(&field[..end]).ok()
}

fn octal(field: &[u8]) -> Option<u64> {
    u64::from_str_radix(text(field)?.trim(), 8).ok()
}

/// The files of an archive. Anything but regular files with safe paths
/// (links, devices, `../x`) is an error.
pub fn unpack(archive: &[u8]) -> Result<Vec<File>, String> {
    let damaged = || "the archive is damaged".to_string();
    let mut files: Vec<File> = Vec::new();
    let mut rest = archive;
    loop {
        let (h, after) = rest.split_at_checked(BLOCK).ok_or_else(damaged)?;
        if h.iter().all(|b| *b == 0) {
            return Ok(files);
        }
        if octal(&h[148..156]) != Some(checksum(h)) {
            return Err(damaged());
        }
        let (name, prefix) = (text(&h[..100]).ok_or_else(damaged)?, text(&h[345..500]).ok_or_else(damaged)?);
        let path = if prefix.is_empty() { name.to_string() } else { format!("{prefix}/{name}") };
        if !matches!(h[156], b'0' | 0) {
            return Err(format!("the archive has '{path}', which is not a regular file"));
        }
        if !is_safe(&path) || files.iter().any(|(p, _)| *p == path) {
            return Err(format!("the archive has an invalid path '{path}'"));
        }
        let size = octal(&h[124..136]).and_then(|n| usize::try_from(n).ok()).ok_or_else(damaged)?;
        let data = after.get(..size).ok_or_else(damaged)?;
        files.push((path, data.to_vec()));
        rest = size.checked_next_multiple_of(BLOCK).and_then(|n| after.get(n..)).ok_or_else(damaged)?;
    }
}

/// Writes `files` under `dir`.
pub fn write(files: &[File], dir: &Path) -> Result<(), String> {
    for (path, data) in files {
        let p = dir.join(path);
        std::fs::create_dir_all(p.parent().unwrap_or(dir))
            .and_then(|_| std::fs::write(&p, data))
            .map_err(|e| format!("cannot write '{}': {e}", p.display()))?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn round_trip() {
        let long = format!("Sources/{}/{}.swift", "d".repeat(90), "f".repeat(80));
        let files: Vec<File> = vec![
            ("tinyswift.toml".into(), b"[package]\n".to_vec()),
            ("Sources/empty.swift".into(), Vec::new()),
            ("Sources/block.swift".into(), vec![b'x'; 512]),
            (long, "// ü\n".as_bytes().to_vec()),
        ];
        let archive = pack(&files).unwrap();
        assert_eq!(archive.len() % 512, 0);
        assert_eq!(unpack(&archive).unwrap(), files);
        for cut in [0, 100, 512, 600, archive.len() - 1024] {
            assert!(unpack(&archive[..cut]).is_err(), "{cut}");
        }
        let mut flipped = archive;
        flipped[3] ^= 1;
        assert_eq!(unpack(&flipped).unwrap_err(), "the archive is damaged");
    }

    #[test]
    fn unsafe_archives() {
        for bad in ["../x", "/etc/x", "a/../../x", "a//b", "./a", "c:x", "a\\b", ""] {
            assert!(pack(&[(bad.into(), Vec::new())]).is_err(), "{bad}");
        }
        assert!(pack(&[("a".repeat(101), Vec::new())]).unwrap_err().contains("too long"));
        // The same paths in an archive made by something else.
        let forge = |edit: &dyn Fn(&mut [u8])| {
            let mut a = pack(&[("aaaa".into(), b"data".to_vec())]).unwrap();
            edit(&mut a[..512]);
            let sum = format!("{:06o}\0 ", checksum(&a[..512]));
            a[148..156].copy_from_slice(sum.as_bytes());
            unpack(&a)
        };
        assert!(forge(&|_| ()).is_ok());
        assert!(forge(&|h| h[..4].copy_from_slice(b"../x")).unwrap_err().contains("invalid path"));
        assert!(forge(&|h| h[..4].copy_from_slice(b"/etc")).unwrap_err().contains("invalid path"));
        assert!(forge(&|h| h[156] = b'2').unwrap_err().contains("not a regular file"));
        assert!(forge(&|h| h[124..135].copy_from_slice(b"77777777777")).unwrap_err().contains("damaged"));
    }
}
