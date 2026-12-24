// Assigning to `self` in methods of noncopyable structs: the new value is
// built first, then the old one is destroyed (its deinit runs).

struct Ticket: ~Copyable {
    var id: Int
    var holder: String
    deinit { print("drop ticket \(id) of \(holder)") }

    mutating func renew() {
        self = Ticket(id: id + 100, holder: holder + "+")
    }

    mutating func replace(with other: consuming Ticket) {
        self = other
    }

    consuming func reissued() -> Ticket {
        self = Ticket(id: id * 2, holder: "office")
        return self
    }
}

struct Wallet: ~Copyable {
    var ticket: Ticket
    var cash: Int

    mutating func reset() {
        self = Wallet(ticket: Ticket(id: 0, holder: "nobody"), cash: 0)
    }
}

func renewing() {
    var t = Ticket(id: 1, holder: "ann")
    t.renew()
    print("renewed:", t.id, t.holder)
    t.renew()
    print("renewed:", t.id, t.holder)
}

func replacing() {
    var t = Ticket(id: 2, holder: "bob")
    t.replace(with: Ticket(id: 3, holder: "cy"))
    print("replaced:", t.id, t.holder)
}

func reissuing() {
    let t = Ticket(id: 4, holder: "dee")
    let u = t.reissued()
    print("reissued:", u.id, u.holder)
}

func resetting() {
    var w = Wallet(ticket: Ticket(id: 5, holder: "eve"), cash: 20)
    w.reset()
    print("reset:", w.ticket.id, w.cash)
}

renewing()
replacing()
reissuing()
resetting()
