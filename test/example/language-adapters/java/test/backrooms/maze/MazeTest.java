package backrooms.maze;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import backrooms.Rng;
import java.util.Arrays;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

class MazeTest {
    private final Maze maze = Maze.carve(8, 5, new Rng(7));

    @ParameterizedTest
    @ValueSource(longs = {0, 7, 4294967295L})
    void everyCellIsReached(long seed) {
        assertTrue(Arrays.stream(Maze.carve(6, 4, new Rng(seed)).distances(Maze.START)).allMatch(steps -> steps >= 0));
    }

    @Nested
    class Passages {
        @Test
        void openBothWays() {
            for (int cell = 0; cell < maze.size(); cell++) {
                for (Side side : Side.values()) {
                    int from = cell;
                    maze.through(cell, side).ifPresent(other -> assertEquals(from, maze.through(other, side.opposite()).orElseThrow()));
                }
            }
        }
    }
}
