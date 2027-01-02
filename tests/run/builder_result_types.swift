// A type whose initializer takes a closure for a result builder, as the
// result of functions and the type of variables.
@resultBuilder enum Lines {
    static func buildBlock(_ parts: String...) -> String { parts.joined(separator: "|") }
}

struct Page {
    let text: String

    init(_ title: String, @Lines body: () -> String) {
        text = title + ": " + body()
    }
}

func titled(_ title: String, @Lines _ body: () -> String) -> Page { Page(title, body: body) }

var empty: Page { Page("empty") { "nothing" } }

extension Page {
    static func short() -> Page {
        let n = 2
        return Page("short") {
            "a"
            "\(n)"
        }
    }
}

print(titled("one") { "x"; "y" }.text)
print(empty.text, Page.short().text)
