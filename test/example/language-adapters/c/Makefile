# Builds the two commands: make, then build/noclip --seed 7 and build/escape --seed 7 --moves ddssa
CC ?= cc
CFLAGS ?= -std=c11 -Wall -Wextra -Wpedantic -O2
CPPFLAGS += -Iinclude
LIBRARY := src/rng.c src/maze.c src/level.c src/game.c src/options.c

all: build/noclip build/escape

build/noclip: src/noclip.c $(LIBRARY) | build
	$(CC) $(CPPFLAGS) $(CFLAGS) -o $@ $^

build/escape: src/escape.c $(LIBRARY) | build
	$(CC) $(CPPFLAGS) $(CFLAGS) -o $@ $^

build:
	mkdir -p $@

clean:
	rm -rf build

.PHONY: all clean
