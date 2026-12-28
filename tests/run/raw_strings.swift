// Raw string literals: escapes need as many `#` as the quotes.
import Foundation
let name = "x"
print(#"a\n"b"\#n\(name) \#(name)"#)
print(#"""#, ##"a"#b"##, #""#.isEmpty, #"\"#)
print(#"""
  one \(name) \
  two \#
  "three" \#(name + #"\q"#) """
  \t|\#t|
  """#)
print("in \(#"raw ")" \#("deep \(#"\d"#)")"#) out")
print(##"""
"""#
"""##)
switch #"\d"# {
case #"\d"#: print("same")
default: print("other")
}
print(#"\#u{41}\u{41}"#, #"http://a//b /* c"#)
let s = #"é\#"ü"#
print(s, s.count)
let parts = [#"a"#, #"b"#]
print(parts.count)
