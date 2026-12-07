#include "backrooms/level.h"

#include <stdlib.h>
#include <string.h>

#define AS_THEME(NUMBER, TITLE, WALL, FLOOR, SANITY) \
    [NUMBER] = { .number = NUMBER, .title = TITLE, .wall = WALL, .floor = FLOOR, .sanity = SANITY },

static const struct theme THEMES[] = { BACKROOMS_THEMES(AS_THEME) };

#define THEME_COUNT ((int)(sizeof THEMES / sizeof THEMES[0]))

_Static_assert(THEME_COUNT == 3, "every level has a theme");

const struct theme *theme_numbered(int number)
{
    return number >= 0 && number < THEME_COUNT ? &THEMES[number] : NULL;
}

bool level_generate(Level *level, uint32_t seed, int width, int height, int number)
{
    Xorshift32 random = xorshift32(seed);
    *level = (Level){ .theme = theme_numbered(number), .seed = seed, .smiler = NO_CELL };
    if (!level->theme || !(level->maze = maze_carve(width, height, &random)))
        return false;
    int size = maze_size(level->maze);
    int *from_start = malloc(sizeof *from_start * (size_t)size);
    int *candidates = malloc(sizeof *candidates * (size_t)size);
    level->water = calloc((size_t)size, sizeof *level->water);
    maze_distances(level->maze, START_CELL, from_start);
    int farthest = 0;
    for (int cell = 0; cell < size; cell++) {
        if (from_start[cell] > from_start[level->exit])
            level->exit = cell;
        if (from_start[cell] > farthest)
            farthest = from_start[cell];
    }
    int wanted = size / 10 > 1 ? size / 10 : 1;
    while (level->water_count < wanted) {
        int cell = (int)xorshift32_below(&random, (uint32_t)size);
        if (cell != START_CELL && cell != level->exit && !level->water[cell]) {
            level->water[cell] = true;
            level->water_count++;
        }
    }
    int threshold = (farthest + 1) / 2, count = 0;
    for (int cell = 0; cell < size; cell++)
        if (from_start[cell] >= threshold && cell != level->exit && !level->water[cell])
            candidates[count++] = cell;
    if (count > 0)
        level->smiler = candidates[xorshift32_below(&random, (uint32_t)count)];
    free(from_start);
    free(candidates);
    return true;
}

void level_free(Level *level)
{
    free(level->maze);
    free(level->water);
    memset(level, 0, sizeof *level);
}

void level_print_banner(const Level *level, FILE *out)
{
    fprintf(out, "Level %d: %s, seed %lu, %d by %d\n", level->theme->number, level->theme->title,
            (unsigned long)level->seed, level->maze->width, level->maze->height);
}

void level_print_summary(const Level *level, FILE *out)
{
    int *distance = malloc(sizeof *distance * (size_t)maze_size(level->maze));
    maze_distances(level->maze, START_CELL, distance);
    fprintf(out, "The exit is %d steps away. Almond water: %d. The smiler is %s.\n", distance[level->exit],
            level->water_count, level->smiler == NO_CELL ? "absent" : "lurking");
    free(distance);
}

static char glyph(const Level *level, int cell, int player, int smiler, const bool *water)
{
    if (cell == player)
        return '@';
    if (cell == smiler)
        return 'S';
    if (cell == level->exit)
        return 'E';
    return water[cell] ? '~' : level->theme->floor;
}

void level_draw(const Level *level, int player, int smiler, const bool *water, FILE *out)
{
    const Maze *maze = level->maze;
    int columns = 2 * maze->width + 1, rows = 2 * maze->height + 1;
    char *map = malloc((size_t)(columns * rows));
    memset(map, level->theme->wall, (size_t)(columns * rows));
    for (int cell = 0; cell < maze_size(maze); cell++) {
        int x = 2 * (cell % maze->width) + 1, y = 2 * (cell / maze->width) + 1;
        map[y * columns + x] = glyph(level, cell, player, smiler, water);
        if (maze_open_toward(maze, cell, SIDE_EAST))
            map[y * columns + x + 1] = level->theme->floor;
        if (maze_open_toward(maze, cell, SIDE_SOUTH))
            map[(y + 1) * columns + x] = level->theme->floor;
    }
    for (int row = 0; row < rows; row++)
        fprintf(out, "%.*s\n", columns, map + row * columns);
    free(map);
}
