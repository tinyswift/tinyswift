// Lines longer than the buffer of standard input, and line breaks at its end.
var lines = 0
while let line = readLine() {
    lines += 1
    print(lines, line.utf8.count, line.prefix(3), line.suffix(2))
}
