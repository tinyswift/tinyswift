// args: alpha beta
// Command-line arguments and standard input (from process_io.in).
let args = CommandLine.arguments
var rest: [String] = []
for i in 1..<args.count {
    rest.append(args[i])
}
print(args.count, rest)
var total = 0
var words: [String] = []
var count = 0
while let line = readLine() {
    count += 1
    if let n = Int(line) {
        total += n
    } else {
        words.append(line)
    }
}
print("lines:", count, "total:", total, "words:", words)
let none: String? = readLine()
print(none == nil)
