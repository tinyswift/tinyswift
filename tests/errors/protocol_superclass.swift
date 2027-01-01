// expect-error: 5:8: 'Named' requires that 'S' inherit from 'Base'
class Base {}
protocol Named: Base {}
class Good: Base, Named {}
struct S: Named {}
