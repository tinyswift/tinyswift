// Foundation's URLs: their parts, paths, relative ones and components.
// flags: -lc
import Foundation

func show(_ url: URL) {
    print(url)
    print(" ", url.scheme ?? "-", url.host ?? "-", url.port ?? 0, url.user ?? "-", url.path, url.query ?? "-", url.fragment ?? "-")
    print(" ", url.lastPathComponent, url.pathExtension, url.pathComponents, url.hasDirectoryPath, url.isFileURL)
}
show(URL(string: "https://user:secret@example.com:8080/a/b.txt?x=1&y=2#top")!)
show(URL(string: "http://example.com")!)
show(URL(string: "https://example.com/some/folder/")!)
show(URL(string: "mailto:someone@example.com")!)
show(URL(string: "https://example.com/caf%C3%A9%20bar/x.tar.gz")!)
print(URL(string: "") == nil, URL(string: "http://exa mple.com") == nil, URL(string: "https://example.com/a b")!)

let base = URL(string: "https://example.com/docs/guide/index.html")!
for text in ["intro.html", "../api/", "/root", "?q=1", "#part", "//other.org/x", "https://swift.org", "./a/./b/../c"] {
    let url = URL(string: text, relativeTo: base)!
    print(text, url.absoluteString, url.absoluteURL == url)
}
let relative = URL(string: "a/b?c", relativeTo: base)!
print(relative, relative.relativeString, relative.relativePath, relative.path, relative.baseURL!)

let folder = URL(string: "https://example.com/files")!
print(folder.appendingPathComponent("my report.pdf"))
print(folder.appendingPathComponent("a/b/"), folder.appending(path: "/c"), folder.appending(component: "x/y"))
print(folder.appendingPathComponent("sub", isDirectory: true))
print(folder.appendingPathComponent("z.txt").deletingPathExtension().appendingPathExtension("md"))
print(folder.appendingPathComponent("p/q").deletingLastPathComponent())
print(folder.appending(queryItems: [URLQueryItem(name: "q", value: "a&b=c d"), URLQueryItem(name: "flag", value: nil)]))
var changing = folder
changing.appendPathComponent("one")
changing.appendPathExtension("json")
changing.append(queryItems: [URLQueryItem(name: "n", value: "1")])
print(changing, URL(string: "https://e.com/a/../b/./c")!.standardized)

let file = URL(fileURLWithPath: "/no such folder/notes.txt")
print(file, file.path, file.isFileURL, file.deletingLastPathComponent().path)

var parts = URLComponents()
parts.scheme = "https"
parts.host = "api.example.com"
parts.path = "/v1/search items"
parts.queryItems = [URLQueryItem(name: "q", value: "swift & c"), URLQueryItem(name: "page", value: "2")]
parts.fragment = "results"
print(parts.string!, parts.url!.absoluteString)
print(parts.query!, parts.percentEncodedQuery!, parts.percentEncodedPath)
parts.port = 8443
parts.user = "me"
parts.queryItems = nil
print(parts.url!)
let read = URLComponents(string: "https://example.com/find?name=Ann%20Lee&empty=&none&n=3")!
for item in read.queryItems! { print(item.name, item.value ?? "nil") }
print(read.queryItems!.first { $0.name == "n" }?.value ?? "missing", read.queryItems![0])
var wrong = URLComponents()
wrong.host = "a"
wrong.path = "b"
print(wrong.url == nil, wrong.string ?? "none")
print(URLComponents(url: base, resolvingAgainstBaseURL: false)!.path)

print("a b/c?d=é&f".addingPercentEncoding(withAllowedCharacters: .urlQueryAllowed)!)
print("a b/c?d".addingPercentEncoding(withAllowedCharacters: .urlHostAllowed)!)
print("50%25%20caf%C3%A9".removingPercentEncoding!, "100%".removingPercentEncoding ?? "invalid", "%FF".removingPercentEncoding ?? "invalid")
print("name=x+y".addingPercentEncoding(withAllowedCharacters: .alphanumerics)!)

struct Link: Codable, Hashable { var title: String; var url: URL }
let link = Link(title: "Home", url: URL(string: "https://example.com/a?b=1")!)
let encoder = JSONEncoder()
encoder.outputFormatting = [.sortedKeys, .withoutEscapingSlashes]
let json = try encoder.encode(link)
print(String(data: json, encoding: .utf8)!, try JSONDecoder().decode(Link.self, from: json) == link)
let links: Set = [link, link]
print(links.count, [folder: 1][URL(string: "https://example.com/files")!] ?? 0)
