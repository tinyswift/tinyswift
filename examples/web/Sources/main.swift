// A web service on the Net package, and a client for it.
//
//     tinyswift run -- serve 8080        # serve until stopped
//     tinyswift run -- get 8080 /hello   # in another terminal
import Net

func route(_ request: HTTPRequest) -> HTTPResponse {
    switch (request.method, request.path) {
    case ("GET", "/"):
        return HTTPResponse(text: "<h1>tinyswift</h1>\n", contentType: "text/html; charset=utf-8")
    case ("GET", "/hello"):
        let name = request.headers["x-name"] ?? "world"
        return HTTPResponse(text: "Hello, \(name)!\n")
    case ("POST", "/reverse"):
        return HTTPResponse(text: String(request.text.reversed()))
    default:
        return HTTPResponse(status: 404, text: "no route for \(request.method) \(request.path)\n")
    }
}

let args = CommandLine.arguments
let mode = args.count > 1 ? args[1] : "serve"
let port = args.count > 2 ? Int(args[2]) ?? 8080 : 8080
if mode == "get" || mode == "post" {
    let path = args.count > 3 ? args[3] : "/"
    var request = HTTPRequest(method: mode == "get" ? "GET" : "POST", path: path, headers: ["x-name": "tinyswift"])
    if args.count > 4 {
        request.body = Array(args[4].utf8)
    }
    if let response = fetch(host: "127.0.0.1", port: port, request) {
        print(response.status, response.text, terminator: "")
    } else {
        print("cannot reach port \(port)")
    }
} else {
    let limit: Int? = args.count > 3 ? Int(args[3]) : nil
    print("serving on port \(port)")
    if !serveHTTP(port: port, limit: limit, route) {
        print("cannot listen on port \(port)")
    }
}
