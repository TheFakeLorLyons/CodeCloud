/* Prints a level: build/noclip --seed 7 --width 8 --height 5 --level 0 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "backrooms/level.h"
#include "backrooms/options.h"

int main(int argc, char **argv)
{
    struct options options;
    int status = options_parse(argc, argv, "noclip", &options);
    if (status >= 0)
        return status;
    Level level;
    if (!level_generate(&level, (uint32_t)options.seed, (int)options.width, (int)options.height, (int)options.level)) {
        fprintf(stderr, "no such level\n");
        return EXIT_FAILURE;
    }
    level_print_banner(&level, stdout);
    level_draw(&level, START_CELL, level.smiler, level.water, stdout);
    level_print_summary(&level, stdout);
    level_free(&level);
    return EXIT_SUCCESS;
}
