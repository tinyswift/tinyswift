class A {}
let maybe: A? = A()
// expect-error: 4:20: 'unowned' may only be applied to class and class-bound protocol types, not 'A?'
let f = { [unowned maybe] in print(maybe === maybe) }
f()
