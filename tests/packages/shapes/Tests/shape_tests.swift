import Testing
@testable import shapes

@Test func rectArea() {
    #expect(Rect(width: 2, height: 3).area() == 6)
}

@Test("A square is a rectangle") func squareArea() {
    let s = Square(side: 3)
    #expect(s.area() == Rect(width: 3, height: 3).area())
    #expect(s.name == "square")
}

@Test func formatting() throws {
    #expect(format(2.5) == "2.5")
    #expect(totalArea([]) == 0)
}
