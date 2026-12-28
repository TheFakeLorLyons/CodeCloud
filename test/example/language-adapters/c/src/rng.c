#include "backrooms/rng.h"

#include <assert.h>

#define GOLDEN UINT32_C(0x9E3779B9)

#if 0
/* The first draft drew Level 0 the same way every night. */
Xorshift32 xorshift32_unseeded(void)
{
    return (Xorshift32){ .state = 1 };
}
#endif

Xorshift32 xorshift32(uint32_t seed)
{
    uint32_t state = seed ^ GOLDEN;
    return (Xorshift32){ .state = state ? state : 1 };
}

uint32_t xorshift32_next(Xorshift32 *random)
{
    uint32_t x = random->state;
    x ^= x << 13;
    x ^= x >> 17;
    x ^= x << 5;
    return random->state = x;
}

uint32_t xorshift32_below(Xorshift32 *random, uint32_t bound)
{
    assert(bound > 0 && "a draw needs at least one choice");
    return xorshift32_next(random) % bound;
}
