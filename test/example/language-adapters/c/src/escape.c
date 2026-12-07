/* Plays a level: build/escape --seed 7 --moves ddssa */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "backrooms/game.h"
#include "backrooms/options.h"

static char *read_all(FILE *in)
{
    size_t size = 0, capacity = 256;
    char *text = malloc(capacity);
    for (int character; text && (character = fgetc(in)) != EOF;) {
        if (size + 1 == capacity) {
            char *grown = realloc(text, capacity *= 2);
            if (!grown) {
                free(text);
                return NULL;
            }
            text = grown;
        }
        text[size++] = (char)character;
    }
    if (text)
        text[size] = '\0';
    return text;
}

int main(int argc, char **argv)
{
    struct options options;
    int status = options_parse(argc, argv, "escape", &options);
    if (status >= 0)
        return status;
    Level level;
    Escape escape;
    if (!level_generate(&level, (uint32_t)options.seed, (int)options.width, (int)options.height, (int)options.level)
        || !escape_begin(&escape, &level)) {
        fprintf(stderr, "no such level\n");
        return EXIT_FAILURE;
    }
    level_print_banner(&level, stdout);
    escape_draw(&escape, stdout);
    char *typed = options.moves ? NULL : read_all(stdin);
    escape_play(&escape, options.moves ? options.moves : typed ? typed : "", stdout);
    escape_draw(&escape, stdout);
    free(typed);
    escape_free(&escape);
    level_free(&level);
    return EXIT_SUCCESS;
}
