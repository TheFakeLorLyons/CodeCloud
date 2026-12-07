/* A level of the Backrooms: its theme, its exit, the almond water lying
 * about, and where the smiler waits, drawn as text. */
#ifndef BACKROOMS_LEVEL_H
#define BACKROOMS_LEVEL_H

#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>

#include "backrooms/maze.h"

/* number, title, wall, floor, sanity */
#define BACKROOMS_THEMES(THEME)                   \
    THEME(0, "The Lobby", '#', '.', 10)           \
    THEME(1, "Habitable Zone", '%', ',', 8)       \
    THEME(2, "Pipe Dreams", '=', ':', 6)

struct theme {
    int number;
    const char *title;
    char wall, floor;
    int sanity;
};

typedef struct level {
    const struct theme *theme;
    uint32_t seed;
    Maze *maze;
    int exit;
    bool *water;
    int water_count;
    int smiler;
} Level;

const struct theme *theme_numbered(int number);
bool level_generate(Level *level, uint32_t seed, int width, int height, int number);
void level_free(Level *level);
void level_print_banner(const Level *level, FILE *out);
void level_print_summary(const Level *level, FILE *out);
void level_draw(const Level *level, int player, int smiler, const bool *water, FILE *out);

#endif
