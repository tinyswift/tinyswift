// Type-checks whole files with the ported checker (see ../checker.swift)
// and prints one verdict for each: "ok", the error as the compiler prints
// it with `--diagnostics=json`, or "skip: <what>" for a file that uses
// something not ported yet. The input file holds the files separated by
// lines of "@@@@". With `--module`, it checks the given files together as
// one program.
import Foundation

// The verdict on `sources` as one program, whose files are in the modules
// that `files` says.
func verdict(_ sources: Sources, _ files: SourceFiles) -> String {
    sources.files = files
    do {
        let tokens = try fileTokens(sources.chars, files)
        var file = try parseProgram(sources.names, sources.chars, files, library, tokens)
        var checker = Checker(library: library)
        try checker.checkFile(&file)
        return "ok"
    } catch let e as Unsupported {
        return "skip: \(e.what)"
    } catch {
        if let d = diagnostic(error) {
            return sources.renderJSON(d)
        }
        return "skip: syntax"
    }
}

// `--module a.swift b.swift ...`: one verdict for the files as a module.
// `Name=a.swift` is a file of the module `Name`; the last file is in the
// one being built, and the others are its dependencies.
func checkFiles(_ files: [String]) -> String {
    let sources = Sources()
    var modules: [String] = []
    for f in files {
        let parts = f.split(separator: "=")
        modules.append(parts.count > 1 ? String(parts[0]) : "")
        guard let text = try? String(contentsOfFile: String(parts.last!), encoding: .utf8) else {
            return "cannot read \(f)"
        }
        sources.add(String(parts.last!), text)
    }
    let root = modules.last!
    var dependencies: [String] = []
    for m in modules where m != root && !dependencies.contains(m) {
        dependencies.append(m)
    }
    return verdict(sources, SourceFiles(starts: sources.starts, modules: modules, root: root, dependencies: dependencies))
}

func checkText(_ text: String) -> String {
    let sources = Sources()
    sources.add("", text)
    return verdict(sources, SourceFiles(starts: [0]))
}

let args = CommandLine.arguments
var library = Library()
if args.count < 3 {
    print("usage: checkdump <library> <file> | checkdump <library> --module <files>")
} else if args[2] == "--module" {
    library = try parseLibrary(String(contentsOfFile: args[1], encoding: .utf8))
    var paths: [String] = []
    for k in 3..<args.count {
        paths.append(args[k])
    }
    print(checkFiles(paths))
} else if let source = try? String(contentsOfFile: args[2], encoding: .utf8) {
    library = try parseLibrary(String(contentsOfFile: args[1], encoding: .utf8))
    var current = ""
    var first = true
    for line in source.split(separator: "\n", omittingEmptySubsequences: false) {
        if line == "@@@@" {
            print(checkText(current))
            current = ""
            first = true
        } else {
            current += (first ? "" : "\n") + line
            first = false
        }
    }
} else {
    print("cannot read \(args[2])")
}
