#ifndef VEC_H
#define VEC_H
#include <stdint.h>
#include <stdbool.h>
#include <stddef.h>

#define VEC_VERSION 3
#define VEC_MAX_LEN 0x100
#define VEC_NAME "vec"

#ifdef __cplusplus
extern "C" {
#endif

/* A 2D vector. */
typedef struct {
    double x, y;
} vec2;

struct particle {
    uint8_t id;
    vec2 pos;
    float mass;
    bool alive;
};
typedef struct particle particle_t;

typedef enum { VEC_OK = 0, VEC_ERR_RANGE = -2, VEC_ERR_OTHER } vec_status;

typedef unsigned int u32;

vec2 vec2_add(vec2 a, vec2 b);
double vec2_dot(const vec2 *a, const vec2 *b);
int64_t vec_sum(const int32_t *values, size_t count);
void vec_fill(int32_t *out, size_t n, int32_t value);
vec_status particle_step(particle_t *p, double dt);
u32 vec_hash(const char *s);
unsigned long long vec_big(void);
int vec_printf(const char *fmt, ...);
void *vec_alloc(size_t n);
static inline int vec_twice(int x) { return 2 * x; }
extern bool vec_ready(int);

#ifdef __cplusplus
}
#endif
#endif
