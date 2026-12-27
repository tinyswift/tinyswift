//! A C program that uses three C libraries built with `build
//! --emit-library` (`tests/library`), for the tests of both compilers.

use std::path::Path;
use std::process::Command;

/// Builds the libraries with `tinyswift` and `flags`, runs the program and
/// returns the libraries' headers.
pub fn c_libraries(tinyswift: &dyn Fn() -> Command, flags: &[&str], dir: &Path) -> Vec<String> {
    let from = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/library");
    let _ = std::fs::remove_dir_all(dir);
    std::fs::create_dir_all(dir).unwrap();
    for f in std::fs::read_dir(&from).unwrap() {
        let f = f.unwrap();
        std::fs::copy(f.path(), dir.join(f.file_name())).unwrap();
    }
    // A second library with the same runtime and types in one program.
    let work = std::fs::read_to_string(from.join("work.swift")).unwrap();
    std::fs::write(dir.join("other.swift"), work.replace("work_", "other_")).unwrap();
    let run = |c: &mut Command| {
        let out = c.current_dir(dir).output().unwrap();
        assert!(out.status.success(), "{c:?}: {}", String::from_utf8_lossy(&out.stderr));
        String::from_utf8_lossy(&out.stdout).into_owned()
    };
    for files in [&["shapes.swift", "triple.c"][..], &["work.swift"], &["other.swift"]] {
        run(tinyswift().args(["build", "--emit-library"]).args(flags).args(files));
    }
    let cc = std::env::var("CC").unwrap_or_else(|_| "cc".into());
    let libraries = ["-L.", "-lshapes", "-lwork", "-lother", "-lm", "-lpthread"];
    run(Command::new(cc).args(["-Werror", "-Wall", "app.c"]).args(libraries).args(["-o", "app"]));
    let want = std::fs::read_to_string(from.join("app.out")).unwrap();
    assert_eq!(run(&mut Command::new(dir.join("app"))), want, "{flags:?}");
    ["shapes.h", "work.h", "other.h"].map(|h| std::fs::read_to_string(dir.join(h)).unwrap()).into()
}
