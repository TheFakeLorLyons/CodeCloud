/* Xorshift32, the generator every noclip shares, so one seed draws the same
 * level in every language. */
#ifndef BACKROOMS_RNG_H
#define BACKROOMS_RNG_H

#include <stdint.h>

typedef struct xorshift32 {
    uint32_t state;
} Xorshift32;

Xorshift32 xorshift32(uint32_t seed);
uint32_t xorshift32_next(Xorshift32 *random);
uint32_t xorshift32_below(Xorshift32 *random, uint32_t bound);

#endif /* BACKROOMS_RNG_H */
