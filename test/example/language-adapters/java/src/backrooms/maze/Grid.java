package backrooms.maze;

import java.util.Arrays;
import java.util.OptionalInt;
import java.util.stream.Stream;

/** Cells numbered row by row from 0 at the top left. */
public abstract sealed class Grid permits Maze {
    /** A neighbor and the side it is on. */
    public record Step(Side side, int cell) {
    }

    protected final int width, height;

    protected Grid(int width, int height) {
        this.width = width;
        this.height = height;
    }

    public final int width() {
        return width;
    }

    public final int height() {
        return height;
    }

    public int size() {
        return width * height;
    }

    public int x(int cell) {
        return cell % width;
    }

    public int y(int cell) {
        return cell / width;
    }

    public OptionalInt neighbor(int cell, Side side) {
        int x = x(cell) + side.dx, y = y(cell) + side.dy;
        return 0 <= x && x < width && 0 <= y && y < height ? OptionalInt.of(y * width + x) : OptionalInt.empty();
    }

    public Stream<Step> steps(int cell) {
        return Arrays.stream(Side.values())
            .flatMap(side -> neighbor(cell, side).stream().mapToObj(other -> new Step(side, other)));
    }
}
