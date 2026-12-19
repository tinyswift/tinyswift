struct P {}
class B: P {}
// expect-error: 2:10: inheritance from non-class type 'P'
