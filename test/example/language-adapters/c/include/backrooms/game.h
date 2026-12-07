/* Escape: walking a level to its exit before the hum or the smiler catches
 * up. Each move is a letter, w a s d to walk and x to wait. */
#ifndef BACKROOMS_GAME_H
#define BACKROOMS_GAME_H

#include <stdbool.h>
#include <stdio.h>

#include "backrooms/level.h"

typedef struct escape {
    const Level *level;
    int player, turn, sanity, smiler;
    bool *water;
} Escape;

bool escape_begin(Escape *escape, const Level *level);
void escape_play(Escape *escape, const char *moves, FILE *out);
void escape_draw(const Escape *escape, FILE *out);
void escape_free(Escape *escape);

#endif
