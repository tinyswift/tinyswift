#include "arrays.h"
double sample_total(const sample *s) {
    double t = s->id + s->last;
    for (int i = 0; i < 3; i++) t += s->tag[i];
    for (int i = 0; i < 4; i++) t += s->weights[i];
    return t;
}
void sample_fill(sample *s, int32_t id) {
    s->id = id;
    for (int i = 0; i < 3; i++) s->tag[i] = (uint8_t)(i + 1);
    for (int i = 0; i < 4; i++) s->weights[i] = 0.5 * i;
    s->last = -1;
}
