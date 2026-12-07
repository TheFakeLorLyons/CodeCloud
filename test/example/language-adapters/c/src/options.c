#include "backrooms/options.h"

#include <ctype.h>
#include <errno.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define NOTE(LEVEL, TITLE, TEXT) "[level " #LEVEL "] " TITLE ": " TEXT "\n\n"

/* A comment opener and closer inside a string, which no reader should take
 * for a comment: */
static const char FIELD_NOTES[] =
    NOTE(0, "almond water", "Drink it. It tastes of almonds, and the hum\ngrows quieter for a while.")
    NOTE(2, "exits", "Some say the exit hums at another pitch. Some say there\nis no exit, only "
                     "/* walls */ repeating \"#include\" and 'main'.")
    NOTE(1, "smilers", "Teeth and eyes in the dark. Walk away slowly; it\nmoves on every second step.");

static bool is_escape(const char *command)
{
    return strcmp(command, "escape") == 0;
}

static int usage_error(const char *format, const char *flag)
{
    fprintf(stderr, format, flag);
    fputc('\n', stderr);
    return 2;
}

static bool whole_number(const char *text, unsigned long low, unsigned long high, unsigned long *number)
{
    char *end = NULL;
    errno = 0;
    *number = strtoul(text, &end, 10);
    return isdigit((unsigned char)text[0]) && *end == '\0' && errno == 0 && *number >= low && *number <= high;
}

int options_parse(int argc, char **argv, const char *command, struct options *options)
{
    *options = (struct options){ .width = 8, .height = 5 };
    const unsigned long largest_side = 1000;
    const struct numeric_option {
        const char *flag;
        unsigned long low, high, *number;
    } numeric[] = {
        { "--seed", 0, UINT32_MAX, &options->seed },
        { "--width", 1, largest_side, &options->width },
        { "--height", 1, largest_side, &options->height },
        { "--level", 0, 2, &options->level },
    };
    for (int index = 1; index < argc; index += 2) {
        const char *flag = argv[index], *value = index + 1 < argc ? argv[index + 1] : NULL;
        const struct numeric_option *found = NULL;
        for (size_t at = 0; at < sizeof numeric / sizeof *numeric; at++)
            if (strcmp(flag, numeric[at].flag) == 0)
                found = &numeric[at];
        if (strcmp(flag, "-h") == 0 || strcmp(flag, "--help") == 0) {
            printf("usage: %s [--seed N] [--width W] [--height H] [--level 0|1|2]%s\n\n%s", command,
                   is_escape(command) ? " [--moves wasdx]" : "", FIELD_NOTES);
            return EXIT_SUCCESS;
        } else if (found) {
            if (!value || !whole_number(value, found->low, found->high, found->number)) {
                fprintf(stderr, "%s takes a whole number from %lu to %lu\n", flag, found->low, found->high);
                return 2;
            }
        } else if (strcmp(flag, "--moves") == 0 && is_escape(command)) {
            if (!value)
                return usage_error("%s takes a value", flag);
            options->moves = value;
        } else {
            return usage_error("unknown option %s", flag);
        }
    }
    return -1;
}
