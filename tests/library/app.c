#include "shapes.h"
#include "work.h"
#include "other.h"
#include <stdio.h>
#include <pthread.h>
static void *many(void *arg) {
    int64_t bad = 0;
    for (int i = 0; i < 20000; i++) {
        Vec2 v = geo_add((Vec2){i, 1}, (Vec2){(intptr_t)arg, 2});
        bad += v.x != i + (intptr_t)arg || v.y != 3 || work_text(5) != 10 || geo_tree() != 11;
    }
    return (void *)(intptr_t)bad;
}
int main(void) {
    Vec2 v = geo_add((Vec2){1, 2}, (Vec2){0.5, 4});
    int32_t xs[] = {1, 2, 3, 40};
    printf("%g %g %lld\n", v.x, v.y, (long long)geo_sum(xs, 4));
    int here;
    Shape b = {1, {{1, 2}, {3, 4}}, {5, 6.5f}, 0, (const uint8_t *)"b", &here, false}, a = b;
    a.next = &b; a.tag = 255;
    Shape f = geo_flip(a, true);
    printf("%d %g %g %d %g %d %s %d %d\n", f.tag, f.corners[0].x, f.corners[1].y, f.mixed._0, f.mixed._1, f.next == 0, f.name, f.data == &here, f.on);
    bool found = geo_last(&a) == &b;
    printf("%d %d %d\n", found, b.on, a.on);
    printf("%d %d\n", geo_not(true), geo_not(false));
    printf("%d\n", geo_small(-3, 250, -7, 4000000000u, 1.5f, 2.25, 18446744073709551615u, -300));
    printf("%g %d\n", geo_float(3), geo_byte(511));
    Pair_Double_Int32 p = geo_swap((Pair_Int32_Double){7, 1.25});
    printf("%g %d %d\n", p.first, p.second, geo_raw(&here) == &here);
    geo_greet(2);
    printf("%d\n", geo_triple(5));
    printf("%lld\n", (long long)(work_start(20) >= 0));
    printf("%lld\n", (long long)(other_start(20) >= 0));
    pthread_t t[4];
    int64_t bad = 0;
    for (intptr_t i = 0; i < 4; i++) pthread_create(&t[i], 0, many, (void *)i);
    for (int i = 0; i < 4; i++) { void *r; pthread_join(t[i], &r); bad += (intptr_t)r; }
    printf("bad %lld\n", (long long)bad);
    return 0;
}
