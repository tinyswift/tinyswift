// Multi-line string literals: indentation, escapes, interpolation, nesting.

let name = "tinyswift"
let poem = """
    Roses are "red",
      violets are ""blue"".
    \"""
    ""\"

    \(name)\t\u{e9}é \\
    """
print(poem)

print("[\("""
  """)]", """

    """.isEmpty, """


    """ == "\n")

let long = """
  one \
  line \   
    here

  """
print(long, long.count)

// The closing quotes set the indentation.
print("""
    kept
  less
  """)
print("""
flush
  left
""")

func page(title: String, items: [String]) -> String {
    let list = items.map { "- \($0)" }.joined(separator: "\n")
    return """
        <h1>\(title)</h1>
        \(items.isEmpty ? "nothing" : """
            items:
            \(list)
            """)
        \(
            // A comment with ) and """ in it.
            items.count /* ")" */ + 1
        ) lines
        """
}
print(page(title: "A", items: ["x", "y"]))
print(page(title: "B", items: []))

print("inline \("""
  nested \("quotes")
  """)!")

switch poem.isEmpty ? "" : """
  a
  b
  """ {
case """
  a
  b
  """:
    print("matched")
default:
    print("no")
}

enum Text: String {
    case usage = """
        usage: tool
          --help
        """
}
print(Text.usage.rawValue)
print("""
	tabs
		inside
	""")
