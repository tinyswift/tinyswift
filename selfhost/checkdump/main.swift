// Type-checks whole files with the ported checker (see ../checker.swift)
// and prints one verdict for each: "ok", "<line>:<column>: error:
// <message>", or "skip: <what>" for a file that uses something not ported
// yet. The input file holds the files separated by lines of "@@@@". With
// `--module`, it checks the given files together as one program, and names
// the file of an error too.
import Foundation

// A message for the user, and where in the source it belongs.
struct Failure {
    let message: String
    let at: Int
}

// The verdict on the files named `names`, whose texts start at `starts` in
// `chars`, as one program.
func verdict(_ names: [String], _ chars: [Character], _ sources: SourceFiles) -> String {
    let starts = sources.starts
    var failure = Failure(message: "", at: 0)
    do {
        let file = try parseProgram(names, chars, sources, library, fileTokens(chars, sources))
        var checker = Checker(library: library)
        try checker.checkFile(file)
        return "ok"
    } catch let e as LexError {
        failure = Failure(message: e.message, at: e.at)
    } catch let e as ParseError {
        // "unsupported: ..." marks what the ported parser lacks.
        if e.message.hasPrefix("unsupported:") {
            return "skip: syntax"
        }
        failure = Failure(message: e.message, at: e.at)
    } catch let e as CheckError {
        failure = Failure(message: e.message, at: e.at)
    } catch let e as Unsupported {
        return "skip: \(e.what)"
    } catch {
        return "skip"
    }
    if failure.at < 0 {
        return "error: \(plainMessage(failure.message))"
    }
    var file = 0
    for k in 0..<starts.count where starts[k] <= failure.at {
        file = k
    }
    let (line, column) = lineColumn(chars, starts[file], failure.at)
    let name = names.count > 1 ? names[file] + ":" : ""
    return "\(name)\(line):\(column): error: \(plainMessage(failure.message))"
}

// `--module a.swift b.swift ...`: one verdict for the files as a module.
// `Name=a.swift` is a file of the module `Name`; the last file is in the
// one being built, and the others are its dependencies.
func checkFiles(_ files: [String]) -> String {
    var chars: [Character] = []
    var starts: [Int] = []
    var paths: [String] = []
    var modules: [String] = []
    for f in files {
        let parts = f.split(separator: "=")
        paths.append(parts.last!)
        modules.append(parts.count > 1 ? parts[0] : "")
        guard let text = try? String(contentsOfFile: parts.last!, encoding: .utf8) else {
            return "cannot read \(f)"
        }
        if let last = chars.last, last != "\n" {
            chars.append("\n")
        }
        starts.append(chars.count)
        chars += Array(text)
    }
    let root = modules.last!
    var dependencies: [String] = []
    for m in modules where m != root && !dependencies.contains(m) {
        dependencies.append(m)
    }
    let sources = SourceFiles(starts: starts, modules: modules, root: root, dependencies: dependencies)
    return verdict(paths, chars, sources)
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
            print(verdict([""], Array(current), SourceFiles(starts: [0])))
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
