#include <stdint.h>
typedef struct {
    int32_t id;
    uint8_t tag[3];
    double weights[4];
    int16_t last;
} sample;
double sample_total(const sample *s);
void sample_fill(sample *s, int32_t id);
