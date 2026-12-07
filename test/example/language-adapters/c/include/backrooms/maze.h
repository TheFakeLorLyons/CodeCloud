/* Level 0's corridors: a grid of cells carved into a maze by a walk that
 * backs up at dead ends, then opened into rooms. */
#pragma once

#include <stdbool.h>

#include "backrooms/rng.h"

enum side { SIDE_NORTH = 1, SIDE_EAST = 2, SIDE_SOUTH = 4, SIDE_WEST = 8 };

struct step {
    enum side side, opposite;
    int dx, dy;
};

/* Every walk, draw, and search goes north, east, south, west, in that order. */
extern const struct step STEPS[4];

#define START_CELL 0
#define NO_CELL (-1)

typedef struct maze {
    int width, height;
    unsigned char passages[];
} Maze;

Maze *maze_carve(int width, int height, Xorshift32 *random);
int maze_neighbor(const Maze *maze, int cell, const struct step *step);
int maze_through(const Maze *maze, int cell, enum side side);
void maze_distances(const Maze *maze, int origin, int *distance);

static inline int maze_size(const Maze *maze)
{
    return maze->width * maze->height;
}

static inline bool maze_open_toward(const Maze *maze, int cell, enum side side)
{
    return (maze->passages[cell] & side) != 0;
}
