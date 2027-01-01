// Foundation's `Scanner`.
import Foundation

let s = Scanner(string: "width: 12 px,  height:3.5e1 cm; rest")
print(s.scanUpToString(":") ?? "none", s.scanString(":") ?? "none", s.scanInt() ?? 0)
print(s.scanCharacters(from: .letters) ?? "none", s.scanInt() ?? -1, s.scanCharacter() ?? "?")
print(s.scanString("HEIGHT") ?? "none", s.scanDouble() ?? 0, s.scanString(":") ?? "none", s.scanDouble() ?? 0)
print(s.scanUpToCharacters(from: [";"]) ?? "none", s.isAtEnd, String(s.string[s.currentIndex...]))
_ = s.scanCharacter()
print(s.scanUpToString("zzz") ?? "none", s.isAtEnd, s.scanCharacter() == nil)

let exact = Scanner(string: " -7 +8 99999999999999999999 x")
exact.charactersToBeSkipped = nil
exact.caseSensitive = true
print(exact.scanInt() == nil, exact.scanString(" ") == " ", exact.scanInt() ?? 0)
exact.charactersToBeSkipped = .whitespaces
print(exact.scanInt() ?? 0, exact.scanInt() == Int.max, exact.scanString("X") == nil, exact.scanString("x") ?? "none")

let hex = Scanner(string: "0xFF 1a 42")
print(hex.scanInt(representation: .hexadecimal) ?? 0, hex.scanUInt64(representation: .hexadecimal) ?? 0, hex.scanUInt64() ?? 0)
