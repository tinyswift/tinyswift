//! Semantic versions and version requirements, for packages from a
//! registry: `1.4.0`, `2.0.0-beta.1`, and `"1.2"`, `"~1.2"`, `">=1.0, <1.5"`.

use std::cmp::Ordering;
use std::fmt;

/// An identifier of a prerelease tag. Numbers sort before words.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
enum Pre {
    Num(u64),
    Word(String),
}

/// `major.minor.patch`, with an optional prerelease tag (`-beta.1`). Build
/// metadata (`+...`) is not accepted: a registry could not tell two such
/// versions apart.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Version {
    major: u64,
    minor: u64,
    patch: u64,
    pre: Vec<Pre>,
}

/// A number without a sign or leading zeros, small enough to add 1 to.
fn number(s: &str) -> Option<u64> {
    let digits = !s.is_empty() && s.bytes().all(|b| b.is_ascii_digit());
    if !digits || (s.len() > 1 && s.starts_with('0')) {
        return None;
    }
    s.parse::<u32>().ok().map(u64::from)
}

fn prerelease(s: &str) -> Option<Vec<Pre>> {
    s.split('.')
        .map(|id| {
            if id.bytes().all(|b| b.is_ascii_digit()) {
                number(id).map(Pre::Num)
            } else if id.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'-') {
                Some(Pre::Word(id.to_string()))
            } else {
                None
            }
        })
        .collect()
}

impl Version {
    pub fn parse(text: &str) -> Option<Version> {
        let p = Partial::parse(text)?;
        Some(Version { major: p.major, minor: p.minor?, patch: p.patch?, pre: p.pre })
    }

    fn release(major: u64, minor: u64, patch: u64) -> Version {
        Version { major, minor, patch, pre: Vec::new() }
    }

    fn triple(&self) -> (u64, u64, u64) {
        (self.major, self.minor, self.patch)
    }

    pub fn is_prerelease(&self) -> bool {
        !self.pre.is_empty()
    }
}

impl Ord for Version {
    fn cmp(&self, other: &Version) -> Ordering {
        self.triple().cmp(&other.triple()).then_with(|| match (self.is_prerelease(), other.is_prerelease()) {
            (true, false) => Ordering::Less,
            (false, true) => Ordering::Greater,
            _ => self.pre.cmp(&other.pre),
        })
    }
}

impl PartialOrd for Version {
    fn partial_cmp(&self, other: &Version) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl fmt::Display for Version {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}.{}.{}", self.major, self.minor, self.patch)?;
        for (i, p) in self.pre.iter().enumerate() {
            f.write_str(if i == 0 { "-" } else { "." })?;
            match p {
                Pre::Num(n) => write!(f, "{n}")?,
                Pre::Word(w) => f.write_str(w)?,
            }
        }
        Ok(())
    }
}

/// A version in a requirement, which may leave out its last parts.
struct Partial {
    major: u64,
    minor: Option<u64>,
    patch: Option<u64>,
    pre: Vec<Pre>,
}

impl Partial {
    fn parse(text: &str) -> Option<Partial> {
        let (numbers, pre) = match text.split_once('-') {
            Some((n, p)) => (n, prerelease(p)?),
            None => (text, Vec::new()),
        };
        let parts: Vec<u64> = numbers.split('.').map(number).collect::<Option<_>>()?;
        if parts.len() > 3 || (!pre.is_empty() && parts.len() < 3) {
            return None;
        }
        Some(Partial { major: parts[0], minor: parts.get(1).copied(), patch: parts.get(2).copied(), pre })
    }

    /// The lowest version it stands for.
    fn low(&self) -> Version {
        Version {
            major: self.major,
            minor: self.minor.unwrap_or(0),
            patch: self.patch.unwrap_or(0),
            pre: self.pre.clone(),
        }
    }

    /// The first release after every version it stands for: `1.3.0` for
    /// `1.2`. `None` for a full version.
    fn next(&self) -> Option<Version> {
        match (self.minor, self.patch) {
            (None, _) => Some(Version::release(self.major + 1, 0, 0)),
            (Some(m), None) => Some(Version::release(self.major, m + 1, 0)),
            _ => None,
        }
    }

    /// The first release that may break users of this one: the leftmost
    /// number that is not zero goes up.
    fn breaking(&self) -> Version {
        match (self.major, self.minor, self.patch) {
            (0, Some(0), Some(p)) => Version::release(0, 0, p + 1),
            (0, Some(m), _) => Version::release(0, m + 1, 0),
            (major, ..) => Version::release(major + 1, 0, 0),
        }
    }
}

/// One part of a requirement: bounds, each with whether it is included.
#[derive(Clone, Debug)]
struct Range {
    low: Option<(Version, bool)>,
    high: Option<(Version, bool)>,
    /// The release whose prereleases it names, if any.
    pre_of: Option<(u64, u64, u64)>,
}

/// A version requirement. `1.2.3` (or `^1.2.3`) takes compatible versions:
/// up to the next change of the leftmost number that is not zero. `~1.2.3`
/// takes patches only, `=1.2.3` that version, and `>`, `>=`, `<`, `<=`
/// compare; parts separated by commas must all hold, and `*` takes any
/// version. A prerelease is taken only when a part names a prerelease of
/// the same release.
#[derive(Clone, Debug)]
pub struct VersionReq {
    text: String,
    ranges: Vec<Range>,
}

impl PartialEq for VersionReq {
    fn eq(&self, other: &VersionReq) -> bool {
        self.text == other.text
    }
}

impl fmt::Display for VersionReq {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str(&self.text)
    }
}

impl VersionReq {
    pub fn parse(text: &str) -> Option<VersionReq> {
        let ranges = text.split(',').map(|p| range(p.trim())).collect::<Option<_>>()?;
        Some(VersionReq { text: text.trim().to_string(), ranges })
    }

    pub fn matches(&self, v: &Version) -> bool {
        self.ranges.iter().all(|r| {
            r.low.as_ref().is_none_or(|(low, inclusive)| v > low || (*inclusive && v == low))
                && r.high.as_ref().is_none_or(|(high, inclusive)| v < high || (*inclusive && v == high))
        }) && (!v.is_prerelease() || self.ranges.iter().any(|r| r.pre_of == Some(v.triple())))
    }
}

fn range(part: &str) -> Option<Range> {
    if part == "*" {
        return Some(Range { low: None, high: None, pre_of: None });
    }
    let (op, rest) = [">=", "<=", ">", "<", "=", "~", "^"]
        .iter()
        .find_map(|op| part.strip_prefix(op).map(|r| (*op, r.trim_start())))
        .unwrap_or(("^", part));
    let p = Partial::parse(rest)?;
    let low = p.low();
    let pre_of = low.is_prerelease().then(|| low.triple());
    let (low, high) = match op {
        "^" => (Some((low, true)), Some((p.breaking(), false))),
        "~" => {
            let high = p.next().unwrap_or_else(|| Version::release(low.major, low.minor + 1, 0));
            (Some((low, true)), Some((high, false)))
        }
        "=" => {
            let high = p.next().map_or((low.clone(), true), |n| (n, false));
            (Some((low, true)), Some(high))
        }
        ">=" => (Some((low, true)), None),
        ">" => (Some(p.next().map_or((low, false), |n| (n, true))), None),
        "<" => (None, Some((low, false))),
        _ => (None, Some(p.next().map_or((low, true), |n| (n, false)))),
    };
    Some(Range { low, high, pre_of })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn v(s: &str) -> Version {
        Version::parse(s).unwrap_or_else(|| panic!("{s}"))
    }

    #[test]
    fn orders_versions() {
        // The order of the Semantic Versioning specification, section 11.
        let sorted = [
            "0.9.10",
            "1.0.0-alpha",
            "1.0.0-alpha.1",
            "1.0.0-alpha.beta",
            "1.0.0-beta",
            "1.0.0-beta.2",
            "1.0.0-beta.11",
            "1.0.0-rc.1",
            "1.0.0",
            "1.2.0",
            "1.10.0",
        ];
        for w in sorted.windows(2) {
            assert!(v(w[0]) < v(w[1]), "{} < {}", w[0], w[1]);
        }
        for s in sorted {
            assert_eq!(v(s).to_string(), s);
        }
        for bad in
            ["", "1", "1.2", "1.2.3.4", "01.2.3", "1.2.3-", "1.2.3-a..b", "1.2.3-01", "1.2.3+b", "1.2.x", "+1.2.3"]
        {
            assert_eq!(Version::parse(bad), None, "{bad}");
        }
    }

    #[test]
    fn matches_requirements() {
        let check = |req: &str, yes: &[&str], no: &[&str]| {
            let r = VersionReq::parse(req).unwrap_or_else(|| panic!("{req}"));
            for s in yes {
                assert!(r.matches(&v(s)), "{req} takes {s}");
            }
            for s in no {
                assert!(!r.matches(&v(s)), "{req} rejects {s}");
            }
        };
        check("1.2.3", &["1.2.3", "1.2.4", "1.9.0"], &["1.2.2", "2.0.0", "2.0.0-beta", "1.3.0-beta"]);
        check("^1", &["1.0.0", "1.9.9"], &["0.9.0", "2.0.0"]);
        check("0.2.3", &["0.2.3", "0.2.9"], &["0.2.2", "0.3.0", "1.0.0"]);
        check("0.0.3", &["0.0.3"], &["0.0.4", "0.0.2"]);
        check("0.0", &["0.0.0", "0.0.9"], &["0.1.0"]);
        check("0", &["0.0.1", "0.9.0"], &["1.0.0"]);
        check("~1.2.3", &["1.2.3", "1.2.9"], &["1.3.0", "1.2.2"]);
        check("~1.2", &["1.2.0", "1.2.9"], &["1.3.0"]);
        check("~1", &["1.0.0", "1.9.0"], &["2.0.0"]);
        check("=1.2.3", &["1.2.3"], &["1.2.4", "1.2.2"]);
        check("=1.2", &["1.2.0", "1.2.7"], &["1.3.0"]);
        check(">=1.0, <1.5", &["1.0.0", "1.4.9"], &["0.9.0", "1.5.0"]);
        check(">1.2", &["1.3.0"], &["1.2.9"]);
        check(">1.2.3", &["1.2.4"], &["1.2.3"]);
        check("<=1.2", &["1.2.9", "0.1.0"], &["1.3.0"]);
        check("<= 1.2.3", &["1.2.3"], &["1.2.4"]);
        check("*", &["0.0.1", "9.0.0"], &["1.0.0-beta"]);
        check("1.0.0-beta.2", &["1.0.0-beta.2", "1.0.0-rc.1", "1.0.0", "1.4.0"], &["1.0.0-beta.1", "1.1.0-beta.3"]);
        for bad in ["", "1.x", "a", ">=", "1.0,", "1.2-beta", "==1.0.0"] {
            assert!(VersionReq::parse(bad).is_none(), "{bad}");
        }
    }
}
