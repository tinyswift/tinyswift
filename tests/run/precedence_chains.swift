// Precedence groups that only relate to each other.
precedencegroup Low {
    associativity: right
}
precedencegroup Middle {
    associativity: left
    higherThan: Low
}
precedencegroup High {
    higherThan: Middle
}
infix operator <|: Low
infix operator <+>: Middle
infix operator <*>: High

func <| (a: String, b: String) -> String { "(\(a) <| \(b))" }
func <+> (a: String, b: String) -> String { "(\(a) <+> \(b))" }
func <*> (a: String, b: String) -> String { "(\(a) <*> \(b))" }

print("a" <| "b" <+> "c" <*> "d" <+> "e" <| "f")
print("a" <*> "b" <+> "c" <| "d")
