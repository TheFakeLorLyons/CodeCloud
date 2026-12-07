#include "backrooms/maze.h"

#include <stdlib.h>
#include <string.h>

const struct step STEPS[4] = {
    { .side = SIDE_NORTH, .opposite = SIDE_SOUTH, .dx = 0, .dy = -1 },
    { .side = SIDE_EAST, .opposite = SIDE_WEST, .dx = 1, .dy = 0 },
    { .side = SIDE_SOUTH, .opposite = SIDE_NORTH, .dx = 0, .dy = 1 },
    { .side = SIDE_WEST, .opposite = SIDE_EAST, .dx = -1, .dy = 0 },
};

#define MAX(a, b) ((a) > (b) ? (a) : (b))

int maze_neighbor(const Maze *maze, int cell, const struct step *step)
{
    int x = cell % maze->width + step->dx;
    int y = cell / maze->width + step->dy;
    if (x < 0 || x >= maze->width || y < 0 || y >= maze->height)
        return NO_CELL;
    return y * maze->width + x;
}

static void open_passage(Maze *maze, int cell, const struct step *step)
{
    int other = maze_neighbor(maze, cell, step);
    maze->passages[cell] |= (unsigned char)step->side;
    maze->passages[other] |= (unsigned char)step->opposite;
}

int maze_through(const Maze *maze, int cell, enum side side)
{
    for (const struct step *step = STEPS; step < STEPS + 4; ++step)
        if (step->side == side)
            return maze_open_toward(maze, cell, side) ? maze_neighbor(maze, cell, step) : NO_CELL;
    return NO_CELL;
}

void maze_distances(const Maze *maze, int origin, int *distance)
{
    int size = maze_size(maze);
    int *queue = malloc(sizeof *queue * (size_t)size);
    int head = 0, tail = 0;
    for (int cell = 0; cell < size; cell++)
        distance[cell] = -1;
    distance[origin] = 0;
    queue[tail++] = origin;
    while (head < tail) {
        int cell = queue[head++];
        for (int index = 0; index < 4; index++) {
            int other = maze_through(maze, cell, STEPS[index].side);
            if (other != NO_CELL && distance[other] < 0) {
                distance[other] = distance[cell] + 1;
                queue[tail++] = other;
            }
        }
    }
    free(queue);
}

Maze *maze_carve(int width, int height, Xorshift32 *random)
{
    int size = width * height;
    Maze *maze = calloc(1, sizeof *maze + (size_t)size);
    bool *visited = calloc((size_t)size, sizeof *visited);
    int *trail = malloc(sizeof *trail * (size_t)size);
    int depth = 0;
    if (!maze || !visited || !trail)
        goto fail;
    maze->width = width;
    maze->height = height;
    visited[START_CELL] = true;
    trail[depth++] = START_CELL;
    while (depth > 0) {
        int current = trail[depth - 1];
        int options[4], count = 0;
        for (int index = 0; index < 4; index++) {
            int other = maze_neighbor(maze, current, &STEPS[index]);
            if (other != NO_CELL && !visited[other])
                options[count++] = index;
        }
        if (count == 0) {
            depth--;
            continue;
        }
        const struct step *step = &STEPS[options[xorshift32_below(random, (uint32_t)count)]];
        int other = maze_neighbor(maze, current, step);
        open_passage(maze, current, step);
        visited[other] = true;
        trail[depth++] = other;
    }
    for (int rooms = MAX(1, size / 6); rooms > 0; rooms--) {
        int cell = (int)xorshift32_below(random, (uint32_t)size);
        const struct step *step = &STEPS[xorshift32_below(random, 4)];
        if (maze_neighbor(maze, cell, step) != NO_CELL)
            open_passage(maze, cell, step);
    }
    free(visited);
    free(trail);
    return maze;
fail:
    free(maze);
    free(visited);
    free(trail);
    return NULL;
}
