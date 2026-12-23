let shapes: [any Shape] = [Circle(radius: 1.5), Rect(width: 2, height: 3), Square(side: 4)]
for s in shapes {
    print("\(s.name): area \(format(s.area()))")
}
print("total \(format(totalArea(shapes)))")
print("formatted \(formatted) numbers")
