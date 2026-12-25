#include <stdint.h>
int64_t apply_twice(int64_t (*f)(int64_t), int64_t x);
void each(int64_t n, void (*visit)(void *ctx, int64_t i), void *ctx);
double integrate(double (*)(double), double a, double b, int32_t steps);
void visit_ints(int32_t (*f)(int32_t *));
