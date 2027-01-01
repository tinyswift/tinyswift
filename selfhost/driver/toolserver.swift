// `tinyswift mcp`: a Model Context Protocol server (JSON-RPC, a message a
// line, on standard input and output) that gives AI coding agents the
// compiler as tools: check, run, test and format, on source text or on files
// and packages. Ported from src/mcp.rs.
import Foundation

// The protocol versions this server speaks, the newest first.
let protocolVersions = ["2025-06-18", "2025-03-26", "2024-11-05"]

// How many basic blocks a program may run before it is stopped, unless the
// client says (a few seconds).
let defaultSteps = 200_000_000

// What a tool answers.
struct ToolResult {
    let text: String
    let isError: Bool
}

// Serves one client until it closes the input.
func serveTools(_ backend: String) throws -> Int32 {
    let server = ToolServer(backend, try parseLibrary(librarySource(backend)))
    var input = MessageReader()
    while true {
        let line = input.lineBytes()
        if line == nil {
            return 0
        }
        guard let text = validText(line!) else {
            throw ConnectionError(message: invalidText)
        }
        if text.trimmingCharacters(in: .whitespacesAndNewlines).isEmpty {
            continue
        }
        var bytes = line!
        if bytes.last == 13 {
            bytes.removeLast()
        }
        var reply: JSONValue? = nil
        do {
            reply = try server.handle(try readJSON(bytes), text)
        } catch let e as JSONError {
            reply = response(.null, errorField(-32700, "parse error: \(e.message)"))
        }
        if let r = reply, !writeAll(1, r.encoded + "\n") {
            throw ConnectionError(message: systemError())
        }
    }
}

func response(_ id: JSONValue, _ outcome: JSONField) -> JSONValue {
    return .object([JSONField("jsonrpc", .string("2.0")), JSONField("id", id), outcome])
}

func errorField(_ code: Int, _ message: String) -> JSONField {
    return JSONField("error", .object([JSONField("code", .int(code)), JSONField("message", .string(message))]))
}

final class ToolServer {
    let backend: String
    let library: Library

    init(_ backend: String, _ library: Library) {
        self.backend = backend
        self.library = library
    }

    // The answer to a message, which is `text`, or nil if it is a
    // notification.
    func handle(_ message: JSONValue, _ text: String) throws -> JSONValue? {
        guard let id = message.get("id") else {
            return nil
        }
        let method = message.get("method")?.text ?? ""
        let params = message.get("params") ?? .null
        var result = JSONValue.object([])
        switch method {
        case "initialize":
            result = greeting(params.get("protocolVersion")?.text ?? "")
        case "ping":
            break
        case "tools/list":
            result = .object([JSONField("tools", .array(toolList()))])
        case "tools/call":
            let name = params.get("name")?.text ?? ""
            if !["check", "run", "test", "format"].contains(name) {
                return response(id, errorField(-32602, "unknown tool '\(name)'"))
            }
            do {
                let r = try call(name, params.get("arguments") ?? .null)
                let content = JSONValue.object([JSONField("type", .string("text")), JSONField("text", .string(r.text))])
                result = .object([JSONField("content", .array([content])), JSONField("isError", .bool(r.isError))])
            } catch let e as NotPorted {
                return try passOn(text, id, e)
            }
        default:
            return response(id, errorField(-32601, "unknown method '\(method)'"))
        }
        return response(id, JSONField("result", result))
    }

    // Has the Rust compiler answer the request `text`, which needs what is
    // not ported.
    func passOn(_ text: String, _ id: JSONValue, _ missing: NotPorted) throws -> JSONValue {
        if environment("TINYSWIFT_ONLY_PORTED") != nil {
            return response(id, errorField(-32603, "not ported yet: \(missing.what)"))
        }
        let r = try withTemporaryFile("request.json", text + "\n") { capture([backend, "mcp"], input: $0) }
        guard let reply = parseJSON(r.bytes) else {
            return response(id, errorField(-32603, "'\(backend)' failed: \(r.errors)"))
        }
        return reply
    }

    // The answer to `initialize` from a client that speaks `version`.
    func greeting(_ version: String) -> JSONValue {
        let instructions = "tinyswift compiles a subset of Swift. Use `check` after editing Swift code to get compiler "
            + "errors, `run` to execute a program safely (in an interpreter, with a step limit), `test` to "
            + "run a package's @Test functions and `format` to format code. Each tool takes either "
            + "`source` (the text of main.swift) or `path` (a .swift file or a package directory with tinyswift.toml)."
        let spoken = protocolVersions.contains(version) ? version : protocolVersions[0]
        let tools = JSONValue.object([JSONField("listChanged", .bool(false))])
        let info = JSONValue.object([JSONField("name", .string("tinyswift")), JSONField("version", .string(toolVersion))])
        return .object([
            JSONField("protocolVersion", .string(spoken)),
            JSONField("capabilities", .object([JSONField("tools", tools)])),
            JSONField("serverInfo", info),
            JSONField("instructions", .string(instructions)),
        ])
    }

    // Runs the tool `name`.
    func call(_ name: String, _ arguments: JSONValue) throws -> ToolResult {
        let source = arguments.get("source")?.text
        let path = arguments.get("path")?.text ?? "."
        var sources = Sources()
        do {
            if name == "format" {
                let text = try source ?? readText(path)
                sources.add(source == nil ? path : "main.swift", text)
                let formatted = try reporting { try formatSource(sourceCharacters(text)) }
                return ToolResult(text: String(formatted), isError: false)
            }
            var o = Options()
            sources = try load(name, source, path, &o)
            // The interpreter runs the tests too.
            o.command = name == "check" ? "check" : "run-ir"
            if name == "test" {
                try reporting { try addTestRunner(sources, o, library) }
            }
            let ir = try compile(sources, o, library).ir
            if name == "check" {
                return ToolResult(text: "No errors.", isError: false)
            }
            let steps = arguments.get("max_steps")?.integer ?? defaultSteps
            return try interpret(ir, max(steps, 1), name == "test")
        } catch let e as Diagnostic {
            return ToolResult(text: sources.render(e), isError: name != "check")
        } catch let e as UsageError {
            return ToolResult(text: e.message, isError: true)
        }
    }

    // What to compile, and how: the source text, a file, or a package with
    // its dependencies (and its tests, for `test`).
    func load(_ tool: String, _ source: String?, _ path: String, _ o: inout Options) throws -> Sources {
        o.command = tool
        let isFile = fileExists(path) && !isDirectory(path)
        if tool == "test" && (source != nil || isFile) {
            throw UsageError(message: "`test` needs a package `path`")
        }
        if let text = source {
            let sources = Sources()
            sources.add("main.swift", text)
            return sources
        }
        if isFile {
            o.inputs = [path]
            o.module = moduleName(path)
        } else if fileExists(joinPath(path, manifestName)) {
            try addPackage(try loadPackage(path), &o)
        } else {
            throw UsageError(message: "'\(path)' is neither a .swift file nor a package (no \(manifestName))")
        }
        return try readSources(o)
    }

    // Runs a program in the interpreter, where it cannot touch anything and
    // is stopped after `steps` basic blocks. A test run fails unless its
    // report ends with "✔ Test run ... passed."
    func interpret(_ ir: String, _ steps: Int, _ isTest: Bool) throws -> ToolResult {
        let r = try withTemporaryFile("program.tir", ir) {
            capture([backend, "run-ir", "--sandbox=\(steps)", $0], input: "/dev/null")
        }
        let output = r.output
        let end = r.bytes.isEmpty || r.bytes.last == 10 ? "" : "\n"
        let errors = r.errors + (r.errors.isEmpty || r.errors.utf8.last == 10 ? "" : "\n")
        if r.code != 0 {
            return ToolResult(text: output + end + errors + "[exit status \(r.code)]", isError: true)
        }
        let passed = !isTest || (textLines(output).last ?? "").hasPrefix("✔")
        return ToolResult(text: output + end + errors + "[exit status 0]", isError: !passed)
    }
}

// What `tools/list` answers.
func toolList() -> [JSONValue] {
    func property(_ name: String, _ type: String, _ description: String) -> JSONField {
        return JSONField(
            name, .object([JSONField("type", .string(type)), JSONField("description", .string(description))]))
    }
    func tool(_ name: String, _ title: String, _ description: String, _ more: [JSONField]) -> JSONValue {
        let properties = [
            property("source", "string", "Swift source code (a whole program, as main.swift)"),
            property(
                "path", "string",
                "A .swift file, or a package directory (with tinyswift.toml); default: the current directory"),
        ]
        let schema = JSONValue.object([
            JSONField("type", .string("object")), JSONField("properties", .object(properties + more)),
        ])
        return .object([
            JSONField("name", .string(name)),
            JSONField("title", .string(title)),
            JSONField("description", .string(description)),
            JSONField("inputSchema", schema),
            JSONField("annotations", .object([JSONField("readOnlyHint", .bool(true))])),
        ])
    }
    let steps = property(
        "max_steps", "integer", "Stop the program after this many basic blocks (default \(defaultSteps))")
    return [
        tool(
            "check", "Type-check Swift code",
            "Parses and type-checks the code; returns the compiler error (with file, line, column and the source "
                + "line), or says there is none.",
            []),
        tool(
            "run", "Run a Swift program",
            "Compiles the program and runs it in the tinyswift interpreter (no file, network or process access; "
                + "stopped after a step limit). Returns its output and how it ended.",
            [steps]),
        tool(
            "test", "Run a package's tests",
            "Runs the @Test functions of a package (under Tests/) in the interpreter and returns the report.",
            [steps]),
        tool(
            "format", "Format Swift code",
            "Returns the code formatted as `tinyswift fmt` formats it (files are not changed).",
            []),
    ]
}
