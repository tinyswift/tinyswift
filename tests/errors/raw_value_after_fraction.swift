// expect-error: 2:32: enum case must declare a raw value when the preceding raw value is not an integer
enum A: Double { case a = 1.5, b }
