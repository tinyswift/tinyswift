//! The test of package registries, for the compiler in Rust and the
//! self-hosted command.

use std::path::{Path, PathBuf};
use std::process::Command;

/// Serves the files under `dir` over HTTP on this machine; returns the URL
/// and the paths asked for.
fn serve_files(dir: PathBuf) -> (String, std::sync::Arc<std::sync::Mutex<Vec<String>>>) {
    use std::io::{BufRead, BufReader, Write};
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let url = format!("http://{}", listener.local_addr().unwrap());
    let log = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
    let seen = log.clone();
    std::thread::spawn(move || {
        for stream in listener.incoming() {
            let mut stream = stream.unwrap();
            let mut lines = BufReader::new(stream.try_clone().unwrap()).lines().map_while(Result::ok);
            let Some(first) = lines.next() else { continue };
            lines.take_while(|l| !l.is_empty()).for_each(drop);
            let path = first.split(' ').nth(1).unwrap_or("/").trim_start_matches('/').to_string();
            let (status, body) = match std::fs::read(dir.join(&path)) {
                Ok(b) => ("200 OK", b),
                Err(_) => ("404 Not Found", b"no such file\n".to_vec()),
            };
            seen.lock().unwrap().push(path);
            let head = format!("HTTP/1.1 {status}\r\nContent-Length: {}\r\nConnection: close\r\n\r\n", body.len());
            let _ = stream.write_all(head.as_bytes()).and_then(|_| stream.write_all(&body));
        }
    });
    (url, log)
}

/// Packages are published to a registry, and used from it by name and
/// version, from disk and over HTTP; the lock file pins versions and
/// checksums.
pub fn package_registry(compiler: &dyn Fn() -> Command, dir: &Path) {
    let write = |rel: &str, text: &str| {
        let p = dir.join(rel);
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        std::fs::write(p, text).unwrap();
    };
    let read = |rel: &str| std::fs::read_to_string(dir.join(rel)).unwrap();
    // Runs `tinyswift` in a package; its output and whether it succeeded.
    let tool = |pkg: &str, args: &[&str]| {
        let out =
            compiler().args(args).current_dir(dir.join(pkg)).env("TINYSWIFT_REGISTRY", "../registry").output().unwrap();
        let text = String::from_utf8_lossy(&out.stdout).to_string() + &String::from_utf8_lossy(&out.stderr);
        (out.status.success(), text)
    };
    let ok = |pkg: &str, args: &[&str]| {
        let (success, text) = tool(pkg, args);
        assert!(success, "{args:?}: {text}");
        text
    };
    let fails = |pkg: &str, args: &[&str], message: &str| {
        let (success, text) = tool(pkg, args);
        assert!(!success && text.contains(message), "{args:?}: {text}");
    };
    let units = |version: &str| {
        write("Units/tinyswift.toml", &format!("[package]\nname = \"Units\"\nversion = \"{version}\"\n"));
        write(
            "Units/Sources/units.swift",
            &format!("public func unit() -> String {{\n    return \"m (Units {version})\"\n}}\n"),
        );
    };
    units("1.0.0");
    write("Units/README.md", "# Units\n");
    write("Units/Tests/t.swift", "not published\n");
    write(
        "Geometry/tinyswift.toml",
        "[package]\nname = \"Geometry\"\nversion = \"0.3.0\"\n\n[dependencies]\nUnits = { path = \"../Units\" }\n",
    );
    write(
        "Geometry/Sources/square.swift",
        "import Units\n\npublic func area(_ side: Int) -> String {\n    return \"\\(side * side) \\(unit())\"\n}\n",
    );
    write("App/tinyswift.toml", "[package]\nname = \"App\"\n");
    write("App/Sources/main.swift", "import Geometry\n\nprint(area(3))\n");

    // Publishing.
    fails("Units", &["publish"], "there is no registry directory");
    std::fs::create_dir(dir.join("registry")).unwrap();
    let dry = ok("Units", &["publish", "--dry-run"]);
    assert!(dry.contains("README.md") && dry.contains("Sources/units.swift") && !dry.contains("Tests"), "{dry}");
    assert!(!dir.join("registry/index").exists());
    assert!(ok("Units", &["publish"]).contains("Published Units 1.0.0"));
    fails("Units", &["publish"], "a published version never changes");
    fails("App", &["publish"], "only libraries can be published");
    fails("Geometry", &["publish"], "dependency 'Units' needs a version");
    let manifest = read("Geometry/tinyswift.toml");
    write("Geometry/tinyswift.toml", &manifest.replace("Units\" }", "Units\", version = \"2\" }"));
    fails("Geometry", &["publish"], "no version of 'Units' fits: Geometry requires 2; it has 1.0.0");
    write("Geometry/tinyswift.toml", &manifest.replace("Units\" }", "Units\", version = \"1.0\" }"));
    ok("Geometry", &["publish"]);
    write("units/tinyswift.toml", "[package]\nname = \"units\"\n");
    write("units/Sources/u.swift", "public let u = 1\n");
    if !dir.join("units/README.md").exists() {
        // (On a case-insensitive disk this is the package Units itself.)
        fails("units", &["publish"], "too close to the package 'Units'");
    }
    units("1.0.0");
    // What users would get must compile: here it lacks a dependency.
    write("Bad/tinyswift.toml", "[package]\nname = \"Bad\"\n");
    write("Bad/Sources/b.swift", "public func b() -> Int {\n    return missing()\n}\n");
    fails("Bad", &["publish"], "it does not compile");
    assert!(!dir.join("registry/index/Bad").exists());

    // Using a package, and what it needs.
    fails("App", &["add", "Nope"], "there is no package 'Nope' in the registry");
    fails("App", &["add", "Geometry@9"], "no version of 'Geometry' fits: App requires 9; it has 0.3.0");
    assert_eq!(read("App/tinyswift.toml"), "[package]\nname = \"App\"\n");
    assert_eq!(ok("App", &["add", "Geometry"]), "Added Geometry = \"0.3.0\"\n");
    assert_eq!(ok("App", &["run"]), "9 m (Units 1.0.0)\n");
    let lock = read("App/tinyswift.lock");
    assert!(lock.contains("source = \"registry+../registry\"\nversion = \"0.3.0\"\nchecksum = \""), "{lock}");
    assert!(lock.contains("dependencies = [\"Units 1.0\"]"), "{lock}");

    // A new version changes nothing until `update`.
    units("1.1.0");
    ok("Units", &["publish"]);
    assert_eq!(ok("App", &["run"]), "9 m (Units 1.0.0)\n");
    assert_eq!(read("App/tinyswift.lock"), lock);
    let updated = ok("App", &["update"]);
    assert!(updated.contains("Units registry+../registry @ 1.1.0"), "{updated}");
    assert_eq!(ok("App", &["run"]), "9 m (Units 1.1.0)\n");
    // A yanked version stays where it is locked, and is not chosen anew.
    ok("Units", &["yank", "Units", "1.1.0"]);
    std::fs::remove_dir_all(dir.join("App/.build")).unwrap();
    assert_eq!(ok("App", &["run"]), "9 m (Units 1.1.0)\n");
    ok("App", &["update"]);
    assert_eq!(ok("App", &["run"]), "9 m (Units 1.0.0)\n");
    ok("Units", &["yank", "--undo", "Units", "1.1.0"]);
    fails("Units", &["yank", "Units", "7.0.0"], "there is no 'Units' 7.0.0");
    // A package from a path stands in for the registry's.
    let manifest = read("App/tinyswift.toml");
    units("1.5.0");
    write("App/tinyswift.toml", &format!("{manifest}Units = {{ path = \"../Units\" }}\n"));
    assert_eq!(ok("App", &["run"]), "9 m (Units 1.5.0)\n");
    units("2.0.0");
    fails("App", &["check"], "Geometry 0.3.0 requires 'Units' 1.0, but its version here is 2.0.0");
    write("App/tinyswift.toml", &manifest);
    ok("App", &["check"]);

    // The same registry behind a web server.
    let (url, log) = serve_files(dir.join("registry"));
    write("App/tinyswift.toml", &format!("{manifest}\n[registries]\ndefault = \"{url}/\"\n"));
    assert_eq!(ok("App", &["run"]), "9 m (Units 1.1.0)\n");
    assert!(read("App/tinyswift.lock").contains(&format!("source = \"registry+{url}\"")));
    // With the packages in place, builds need no network.
    log.lock().unwrap().clear();
    ok("App", &["check"]);
    assert_eq!(*log.lock().unwrap(), Vec::<String>::new());
    // A clean checkout needs the archives, not the index.
    std::fs::remove_dir_all(dir.join("App/.build")).unwrap();
    ok("App", &["check"]);
    let mut asked = log.lock().unwrap().clone();
    asked.sort();
    assert_eq!(asked, ["packages/Geometry/Geometry-0.3.0.tar", "packages/Units/Units-1.1.0.tar"]);
    fails("App", &["add", "Nope"], "there is no package 'Nope'");
    fails("Units", &["publish", "--registry", &url], "read-only over the network");
    fails("Units", &["publish", "--registry", "http://r.example"], "must use https");

    // A changed archive is refused, also when the index agrees with it.
    let old = std::fs::read(dir.join("registry/packages/Units/Units-1.1.0.tar")).unwrap();
    let mut new = old.clone();
    let at = new.windows(6).position(|w| w == b"return").unwrap();
    new[at..at + 6].copy_from_slice(b"RETURN");
    std::fs::write(dir.join("registry/packages/Units/Units-1.1.0.tar"), &new).unwrap();
    std::fs::remove_dir_all(dir.join("App/.build")).unwrap();
    fails("App", &["check"], "as expected");
    let index = read("registry/index/Units");
    write("registry/index/Units", &index.replace(&tinyswift::sha256::hex(&old), &tinyswift::sha256::hex(&new)));
    fails("App", &["check"], "as expected");
    let text = read("App/tinyswift.toml");
    write(
        "App/tinyswift.toml",
        &text.replace("[registries]", "Units = \"1.0.0\"\n\n[registries]").replace("0.3.0", ">=0.3"),
    );
    ok("Units", &["yank", "Units", "1.0.0"]);
    fails("App", &["check"], "as expected");
}
