#include "vec.h"
vec2 vec2_add(vec2 a, vec2 b) { return (vec2){ a.x + b.x, a.y + b.y }; }
double vec2_dot(const vec2 *a, const vec2 *b) { return a->x * b->x + a->y * b->y; }
int64_t vec_sum(const int32_t *values, size_t count) { int64_t s = 0; for (size_t i = 0; i < count; i++) s += values[i]; return s; }
void vec_fill(int32_t *out, size_t n, int32_t value) { for (size_t i = 0; i < n; i++) out[i] = value; }
vec_status particle_step(particle_t *p, double dt) { if (dt < 0) return VEC_ERR_RANGE; p->pos.x += dt; p->mass *= 2; return VEC_OK; }
u32 vec_hash(const char *s) { u32 h = 5381; while (*s) h = h * 33 + (unsigned char)*s++; return h; }
unsigned long long vec_big(void) { return 1ULL << 40; }
bool vec_ready(int x) { return x > 0; }
