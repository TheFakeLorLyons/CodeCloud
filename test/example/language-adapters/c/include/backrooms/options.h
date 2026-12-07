/* What both commands take on the command line. */
#ifndef BACKROOMS_OPTIONS_H
#define BACKROOMS_OPTIONS_H

struct options {
    unsigned long seed, width, height, level;
    const char *moves;
};

/* Fills `options`, printing usage and the field notes for --help. Returns
 * -1 to go on, or the exit status to end with. Only escape takes --moves. */
int options_parse(int argc, char **argv, const char *command, struct options *options);

#endif
