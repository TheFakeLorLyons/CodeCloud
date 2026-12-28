package backrooms.maze;

/** The sides of a cell, in the order every walk, draw, and search takes them. */
public enum Side {
    NORTH(0, -1) {
        @Override
        public Side opposite() {
            return SOUTH;
        }
    },
    EAST(1, 0) {
        @Override
        public Side opposite() {
            return WEST;
        }
    },
    SOUTH(0, 1) {
        @Override
        public Side opposite() {
            return NORTH;
        }
    },
    WEST(-1, 0) {
        @Override
        public Side opposite() {
            return EAST;
        }
    };

    final int dx, dy;

    Side(int dx, int dy) {
        this.dx = dx;
        this.dy = dy;
    }

    public abstract Side opposite();

    int bit() {
        return 1 << ordinal();
    }
}
