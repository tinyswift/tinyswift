// Tuple patterns in switch and if case.
enum Light { case red, green }

func describe(_ p: (Int, Int)) -> String {
    switch p {
    case (0, 0):
        return "origin"
    case (let x, 0):
        return "on x at \(x)"
    case (0, let y) where y > 0:
        return "up \(y)"
    case (_, let y):
        return "y \(y)"
    }
}

print(describe((0, 0)), describe((3, 0)), describe((0, 2)), describe((1, -4)))

func act(_ a: Bool, _ l: Light) -> String {
    switch (a, l) {
    case (true, .red): return "stop"
    case (true, .green): return "go"
    case (false, _): return "idle"
    }
}
print(act(true, .red), act(true, .green), act(false, .red))

let name: String? = "x"
switch (name, 2) {
case (nil, _): print("none")
case (let n?, let k): print(n, k)
}

let pair = ("a", 1)
if case ("a", let v) = pair { print("matched", v) }
switch ("cmd", "go") {
case ("cmd", "stop"), ("cmd", "halt"): print("stopping")
case ("cmd", let w): print("cmd", w)
default: print("other")
}
