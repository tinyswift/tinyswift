#include <stdint.h>
int64_t apply_twice(int64_t (*f)(int64_t), int64_t x) { return f(f(x)); }
void each(int64_t n, void (*visit)(void *ctx, int64_t i), void *ctx) {
    for (int64_t i = 0; i < n; i++) visit(ctx, i);
}
double integrate(double (*f)(double), double a, double b, int32_t steps) {
    double h = (b - a) / steps, sum = 0;
    for (int32_t i = 0; i < steps; i++) sum += f(a + (i + 0.5) * h) * h;
    return sum;
}
