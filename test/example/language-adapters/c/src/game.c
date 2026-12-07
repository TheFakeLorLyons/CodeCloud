#include "backrooms/game.h"

#include <stdarg.h>
#include <stdlib.h>
#include <string.h>

enum { WATER_RESTORES = 4, NOTES_SIZE = 64 };

typedef const char *(*act_fn)(Escape *escape, enum side side);

static const char *walk(Escape *escape, enum side side)
{
    int target = maze_through(escape->level->maze, escape->player, side);
    if (target == NO_CELL)
        return "stays at";
    escape->player = target;
    return "to";
}

static const char *wait_in_place(Escape *escape, enum side side)
{
    (void)escape, (void)side;
    return "waits at";
}

static const struct move {
    char letter;
    act_fn act;
    enum side side;
} MOVES[] = {
    { 'w', walk, SIDE_NORTH },
    { 'a', walk, SIDE_WEST },
    { 's', walk, SIDE_SOUTH },
    { 'd', walk, SIDE_EAST },
    { 'x', wait_in_place, 0 },
};

static const struct move *move_for(char letter)
{
    for (size_t index = 0; index < sizeof MOVES / sizeof *MOVES; index++)
        if (MOVES[index].letter == letter)
            return &MOVES[index];
    return NULL;
}

static void say(FILE *out, const char *format, ...)
{
    va_list arguments;
    va_start(arguments, format);
    vfprintf(out, format, arguments);
    va_end(arguments);
    fputc('\n', out);
}

bool escape_begin(Escape *escape, const Level *level)
{
    int size = maze_size(level->maze);
    *escape = (Escape){
        .level = level,
        .player = START_CELL,
        .sanity = level->theme->sanity,
        .smiler = level->smiler,
        .water = malloc(sizeof(bool) * (size_t)size),
    };
    if (!escape->water)
        return false;
    memcpy(escape->water, level->water, sizeof(bool) * (size_t)size);
    return true;
}

static int distance_between(const Maze *maze, int from, int to)
{
    int *distance = malloc(sizeof *distance * (size_t)maze_size(maze));
    maze_distances(maze, from, distance);
    int found = distance[to];
    free(distance);
    return found;
}

static int stalk(const Maze *maze, int smiler, int prey)
{
    int *distance = malloc(sizeof *distance * (size_t)maze_size(maze));
    int next = smiler;
    maze_distances(maze, prey, distance);
    for (int index = 0; distance[smiler] > 0 && index < 4; index++) {
        int other = maze_through(maze, smiler, STEPS[index].side);
        if (other != NO_CELL && distance[other] == distance[smiler] - 1) {
            next = other;
            break;
        }
    }
    free(distance);
    return next;
}

enum ending { STILL_WANDERING, NOCLIPPED, CAUGHT, LOST };

static enum ending ending_of(const Escape *escape)
{
    if (escape->player == escape->level->exit)
        return NOCLIPPED;
    if (escape->smiler == escape->player)
        return CAUGHT;
    return escape->sanity <= 0 ? LOST : STILL_WANDERING;
}

static void print_ending(const Escape *escape, enum ending ending, FILE *out)
{
    switch (ending) {
    case NOCLIPPED:
        say(out, "You noclip through the exit into Level %d after %d turns.", escape->level->theme->number + 1,
            escape->turn);
        break;
    case CAUGHT:
        say(out, "The smiler grins. Caught on turn %d.", escape->turn);
        break;
    case LOST:
        say(out, "The hum drowns out your thoughts. Lost on turn %d.", escape->turn);
        break;
    case STILL_WANDERING:
        say(out, "Still wandering after %d turns.", escape->turn);
        break;
    }
}

void escape_play(Escape *escape, const char *moves, FILE *out)
{
    const Maze *maze = escape->level->maze;
    enum ending ending = STILL_WANDERING;
    for (const char *letter = moves; *letter && ending == STILL_WANDERING; letter++) {
        const struct move *move = move_for(*letter);
        if (!move)
            continue;
        escape->turn++;
        const char *verb = move->act(escape, move->side);
        char notes[NOTES_SIZE] = "";
        if (escape->water[escape->player]) {
            escape->water[escape->player] = false;
            int restored = escape->sanity + WATER_RESTORES;
            escape->sanity = restored < escape->level->theme->sanity ? restored : escape->level->theme->sanity;
            strcat(notes, "; drank almond water");
        }
        escape->sanity--;
        if (escape->smiler != NO_CELL) {
            if (escape->turn % 2 == 0)
                escape->smiler = stalk(maze, escape->smiler, escape->player);
            size_t used = strlen(notes);
            snprintf(notes + used, sizeof notes - used, "; smiler %d away",
                     distance_between(maze, escape->player, escape->smiler));
        }
        say(out, "turn %d: %c %s %d,%d; sanity %d%s", escape->turn, move->letter, verb,
            escape->player % maze->width, escape->player / maze->width, escape->sanity, notes);
        ending = ending_of(escape);
    }
    print_ending(escape, ending, out);
}

void escape_draw(const Escape *escape, FILE *out)
{
    level_draw(escape->level, escape->player, escape->smiler, escape->water, out);
}

void escape_free(Escape *escape)
{
    free(escape->water);
    escape->water = NULL;
}
