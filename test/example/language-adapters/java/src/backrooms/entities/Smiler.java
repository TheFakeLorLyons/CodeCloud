package backrooms.entities;

import backrooms.maze.Maze;

/** Closes in one cell at a time along the shortest way. */
public final class Smiler {
    private Smiler() {
    }

    /** Where it stands after a step toward `prey`. */
    public static int stalk(Maze maze, int smiler, int prey) {
        int[] distance = maze.distances(prey);
        return maze.exits(smiler).filter(cell -> distance[cell] == distance[smiler] - 1).findFirst().orElse(smiler);
    }
}
