package backrooms.game;

import backrooms.maze.Side;
import java.util.Optional;

/** A letter typed: w a s d to walk, and x to wait. */
enum Move {
    W(Side.NORTH), A(Side.WEST), S(Side.SOUTH), D(Side.EAST), X(null);

    private final Side side;

    Move(Side side) {
        this.side = side;
    }

    Optional<Side> side() {
        return Optional.ofNullable(side);
    }

    char letter() {
        return Character.toLowerCase(name().charAt(0));
    }

    /** Nothing for any other character, '\'' and '"' among them. */
    static Optional<Move> typed(int character) {
        return switch (character) {
            case 'w' -> Optional.of(W);
            case 'a' -> Optional.of(A);
            case 's' -> Optional.of(S);
            case 'd' -> Optional.of(D);
            case 'x' -> Optional.of(X);
            default -> Optional.empty();
        };
    }
}
