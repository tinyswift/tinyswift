class Animal {}
class Dog: Animal {}
class Cat: Animal {}
let pets: [Animal] = [Dog(), Cat()]
print("before")
let d = pets[1] as! Dog
print(d)
// expect-trap: Could not cast value of type 'trap_cast.Cat' to 'trap_cast.Dog'
