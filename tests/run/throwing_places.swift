// `try` in front of an assignment covers the getters on the way to the
// place that changes.
struct Missing: Error {
    let id: Int
}

final class Account {
    var name = "new"
    var entries = [1, 2]
}

struct Bank {
    var accounts = [1: Account(), 2: Account()]

    subscript(id: Int) -> Account {
        get throws {
            guard let account = accounts[id] else {
                throw Missing(id: id)
            }
            return account
        }
    }

    var first: Account {
        get throws {
            try self[1]
        }
    }
}

let bank = Bank()
try bank[1].name = "Ada"
try bank.first.name += "!"
try bank[1].entries[0] = 9
try bank.first.entries.append(4)
print(try bank[1].name, try bank.first.entries)
do {
    try bank[3].name = "nobody"
} catch let error as Missing {
    print("no account \(error.id)")
}

func rename(_ id: Int, _ name: String) throws {
    try bank[id].name = name
}

try rename(2, "Grace")
print(try bank[2].name, (try? rename(7, "x")) == nil)
