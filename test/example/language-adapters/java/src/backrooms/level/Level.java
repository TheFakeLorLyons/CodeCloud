package backrooms.level;

import static backrooms.maze.Maze.START;
import static backrooms.maze.Side.*;

import backrooms.Rng;
import backrooms.maze.Maze;
import java.util.Arrays;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.OptionalInt;
import java.util.Set;
import java.util.stream.IntStream;

/**
 * A level of the Backrooms: its theme, its exit, the almond water lying
 * about, and where the smiler waits.
 */
public final class Level implements Drawing {
    public final Theme theme;
    public final Maze maze;
    public final int exit;
    public final Set<Integer> water;
    public final OptionalInt smiler;
    private final long seed;

    private Level(Builder made) {
        theme = made.theme;
        maze = made.maze;
        exit = made.exit;
        water = Set.copyOf(made.water);
        smiler = made.smiler;
        seed = made.seed;
    }

    public static Builder seeded(long seed) {
        return new Builder(seed);
    }

    /** Settles a level in the one order that gives every language the same. */
    public static final class Builder {
        private final long seed;
        private int width = 8, height = 5;
        private Theme theme = Theme.numbered(0);
        private Maze maze;
        private int exit;
        private final Set<Integer> water = new LinkedHashSet<>();
        private OptionalInt smiler = OptionalInt.empty();

        private Builder(long seed) {
            this.seed = seed;
        }

        public Builder sized(int width, int height) {
            this.width = width;
            this.height = height;
            return this;
        }

        public Builder on(int number) {
            theme = Theme.numbered(number);
            return this;
        }

        public Level build() {
            Rng rng = new Rng(seed);
            maze = Maze.carve(width, height, rng);
            int[] fromStart = maze.distances(START);
            int farthest = Arrays.stream(fromStart).max().orElse(0);
            exit = IntStream.range(0, maze.size()).filter(cell -> fromStart[cell] == farthest).findFirst().orElse(START);
            for (int wanted = Math.max(1, maze.size() / 10); water.size() < wanted; ) {
                int cell = rng.below(maze.size());
                if (cell != START && cell != exit) water.add(cell);
            }
            List<Integer> candidates = IntStream.range(0, maze.size())
                .filter(cell -> fromStart[cell] >= (farthest + 1) / 2 && cell != exit && !water.contains(cell))
                .boxed()
                .toList();
            if (!candidates.isEmpty()) smiler = OptionalInt.of(rng.<Integer>choice(candidates));
            return new Level(this);
        }
    }

    public String banner() {
        return String.format("Level %d: %s, seed %d, %d by %d", theme.number(), theme.title(), seed, maze.width(), maze.height());
    }

    public String summary() {
        int steps = maze.distances(START)[exit];
        String mood = smiler.isPresent() ? "lurking" : "absent";
        return "The exit is " + steps + " steps away. Almond water: " + water.size() + ". The smiler is " + mood + ".";
    }

    @Override
    public List<String> rows() {
        return rows(START, smiler, water);
    }

    public List<String> rows(int player, OptionalInt smiler, Set<Integer> water) {
        char[][] rows = new char[2 * maze.height() + 1][2 * maze.width() + 1];
        for (char[] row : rows) Arrays.fill(row, theme.wall());
        for (int cell = 0; cell < maze.size(); cell++) {
            int column = 2 * maze.x(cell) + 1, row = 2 * maze.y(cell) + 1;
            rows[row][column] =
                cell == player ? WANDERER
                    : smiler.isPresent() && cell == smiler.getAsInt() ? SMILER
                    : cell == exit ? EXIT
                    : water.contains(cell) ? WATER
                    : theme.floor();
            if (maze.isOpen(cell, EAST)) rows[row][column + 1] = theme.floor();
            if (maze.isOpen(cell, SOUTH)) rows[row + 1][column] = theme.floor();
        }
        return Arrays.stream(rows).map(String::new).toList();
    }

    @Override
    public String toString() {
        return drawn();
    }
}
