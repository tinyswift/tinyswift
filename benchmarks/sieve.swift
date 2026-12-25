let limit = 20_000_000
var composite = [Bool](repeating: false, count: limit + 1)
var count = 0
var i = 2
while i <= limit {
    if !composite[i] {
        count += 1
        var j = i * i
        while j <= limit {
            composite[j] = true
            j += i
        }
    }
    i += 1
}
print(count)
