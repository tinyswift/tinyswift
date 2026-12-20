//! Self-hosting study, step 1: `selfhost/lexer.swift` (the lexer ported to
//! tinyswift) must lex every test program and example exactly like the
//! compiler's own lexer (`src/lexer.rs`).

use std::fmt::Write;
use std::path::{Path, PathBuf};
use std::process::Command;
use tinyswift::lexer::{StrPart, Tok, Token, lex};

/// The ported lexer's output format: flags, kind and text per token.
fn dump(src: &str, tokens: &[Token], indent: &str, out: &mut String) {
    for t in tokens {
        let flags = format!("{}{}", if t.newline_before { "n" } else { "-" }, if t.space_before { "s" } else { "-" });
        let text = &src[t.span.start..t.span.end];
        match &t.tok {
            Tok::Ident(n) => writeln!(out, "{indent}{flags} ident {n}"),
            Tok::Int(_) => writeln!(out, "{indent}{flags} int {text}"),
            Tok::Float(_) => writeln!(out, "{indent}{flags} float {text}"),
            Tok::Eof => writeln!(out, "{indent}{flags} eof"),
            Tok::Str(parts) => {
                writeln!(out, "{indent}{flags} str").unwrap();
                for p in parts {
                    match p {
                        StrPart::Lit(s) => {
                            let e =
                                s.replace('\n', "\\n").replace('\t', "\\t").replace('\r', "\\r").replace('\0', "\\0");
                            writeln!(out, "{indent}  lit {e}").unwrap();
                        }
                        StrPart::Interp(inner) => {
                            writeln!(out, "{indent}  interp").unwrap();
                            dump(src, inner, &format!("{indent}    "), out);
                        }
                    }
                }
                Ok(())
            }
            other => writeln!(out, "{indent}{flags} punct {}", other.spelling()),
        }
        .unwrap();
    }
}

fn swift_files(dir: &Path, out: &mut Vec<PathBuf>) {
    for e in std::fs::read_dir(dir).unwrap() {
        let p = e.unwrap().path();
        if p.extension().is_some_and(|e| e == "swift") {
            out.push(p);
        }
    }
}

#[test]
fn ported_lexer_agrees() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = std::env::temp_dir().join(format!("tinyswift-selfhost-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let exe = dir.join("lexer");
    let out = Command::new(env!("CARGO_BIN_EXE_tinyswift"))
        .arg("build")
        .arg(root.join("selfhost/lexer.swift"))
        .arg("-o")
        .arg(&exe)
        .output()
        .unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    let mut files = Vec::new();
    for d in ["tests/run", "examples", "selfhost"] {
        swift_files(&root.join(d), &mut files);
    }
    files.sort();
    let mut checked = 0;
    for f in files {
        let src = std::fs::read_to_string(&f).unwrap();
        // The port cannot build a character from a scalar yet (no
        // `Unicode.Scalar`), so it keeps `\u{...}` escapes as written.
        if src.contains("\\u{") {
            continue;
        }
        let Ok(tokens) = lex(&src) else { continue };
        let mut want = String::new();
        dump(&src, &tokens, "", &mut want);
        let got = Command::new(&exe).arg(&f).output().unwrap();
        let got = String::from_utf8_lossy(&got.stdout);
        if got != want {
            let line = got.lines().zip(want.lines()).position(|(a, b)| a != b).unwrap_or(0);
            panic!(
                "{}: the ported lexer differs at token line {}:\n  port: {:?}\n  rust: {:?}",
                f.display(),
                line + 1,
                got.lines().nth(line),
                want.lines().nth(line)
            );
        }
        checked += 1;
    }
    assert!(checked > 50, "only {checked} files checked");
    let _ = std::fs::remove_dir_all(&dir);
}
