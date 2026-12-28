package backrooms.maze;

import backrooms.Rng;
import java.util.ArrayDeque;
import java.util.Arrays;
import java.util.BitSet;
import java.util.Deque;
import java.util.List;
import java.util.OptionalInt;
import java.util.stream.IntStream;

/**
 * Corridors carved by a walk that backs up at dead ends, then opened into
 * rooms.
 *
 * <p>Carve one with {@link #carve(int, int, Rng)}.
 */
public final class Maze extends Grid {
    public static final int START = 0;

    /** The open sides of each cell, as bits. */
    private final byte[] open;

    private Maze(int width, int height) {
        super(width, height);
        this.open = new byte[size()];
    }

    public static Maze carve(int width, int height, Rng rng) {
        Maze maze = new Maze(width, height);
        var visited = new BitSet(maze.size());
        Deque<Integer> trail = new ArrayDeque<>(List.of(START));
        visited.set(START);
        while (!trail.isEmpty()) {
            int current = trail.getLast();
            // Step is Grid's, which a Maze has as its own.
            List<Step> unvisited = maze.steps(current).filter(step -> !visited.get(step.cell())).toList();
            if (unvisited.isEmpty()) {
                trail.removeLast();
                continue;
            }
            Step step = rng.choice(unvisited);
            maze.open(current, step.side());
            visited.set(step.cell());
            trail.addLast(step.cell());
        }
        rooms:
        for (int room = 0, rooms = Math.max(1, maze.size() / 6); room < rooms; room++) {
            int cell = rng.below(maze.size());
            Side side = Side.values()[rng.below(4)];
            if (maze.neighbor(cell, side).isEmpty()) continue rooms;
            maze.open(cell, side);
        }
        return maze;
    }

    private void open(int cell, Side side) {
        int other = neighbor(cell, side).orElseThrow();
        open[cell] |= (byte) side.bit();
        open[other] |= (byte) side.opposite().bit();
    }

    public boolean isOpen(int cell, Side side) {
        return (open[cell] & side.bit()) != 0;
    }

    /** The cell on that side, when the way there is open. */
    public OptionalInt through(int cell, Side side) {
        return isOpen(cell, side) ? neighbor(cell, side) : OptionalInt.empty();
    }

    public IntStream exits(int cell) {
        return steps(cell).filter(step -> isOpen(cell, step.side())).mapToInt(Step::cell);
    }

    /** Steps from `origin` to each cell. */
    public int[] distances(int origin) {
        int[] found = new int[size()];
        Arrays.fill(found, -1);
        found[origin] = 0;
        Deque<Integer> queue = new ArrayDeque<>(List.of(origin));
        for (Integer cell; (cell = queue.pollFirst()) != null; ) {
            int next = found[cell] + 1;
            exits(cell).filter(other -> found[other] < 0).forEach(other -> {
                found[other] = next;
                queue.addLast(other);
            });
        }
        return found;
    }
}
