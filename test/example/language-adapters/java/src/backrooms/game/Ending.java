package backrooms.game;

/** How an escape can end. */
public sealed interface Ending {
    int turn();

    record Out(int turn, int nextLevel) implements Ending {
    }

    record Caught(int turn) implements Ending {
    }

    record Lost(int turn) implements Ending {
    }

    record Wandering(int turn) implements Ending {
    }

    default String told() {
        return switch (this) {
            case Out(int turn, var nextLevel) ->
                "You noclip through the exit into Level %d after %d turns.".formatted(nextLevel, turn);
            case Caught caught -> "The smiler grins. Caught on turn " + caught.turn() + ".";
            case Lost lost -> "The hum drowns out your thoughts. Lost on turn " + lost.turn + ".";
            case Wandering __ -> "Still wandering after " + turn() + " turns.";
        };
    }
}
