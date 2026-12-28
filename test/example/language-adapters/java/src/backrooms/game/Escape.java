package backrooms.game;

import backrooms.entities.Smiler;
import backrooms.level.Drawing;
import backrooms.level.Level;
import backrooms.maze.Maze;
import java.util.HashSet;
import java.util.List;
import java.util.Optional;
import java.util.OptionalInt;
import java.util.Set;
import java.util.StringJoiner;
import java.util.function.Consumer;

/**
 * Walking a level to its exit before the hum or the smiler catches up.
 */
public final class Escape implements Drawing {
    private static final int WATER_RESTORES = 4;

    private final Level level;
    private final Set<Integer> water;
    private OptionalInt smiler;
    private int player = Maze.START, turn, sanity;

    public Escape(Level level) {
        this.level = level;
        this.water = new HashSet<>(level.water);
        this.smiler = level.smiler;
        this.sanity = level.theme.sanity();
    }

    /** What one letter brings. It changes the escape it is a turn of. */
    private final class Turn {
        private final Move move;
        private final StringJoiner notes = new StringJoiner("; ");

        Turn(Move move) {
            this.move = move;
            turn++;
        }

        String taken() {
            String verb = move.side().map(this::walked).orElse("waits at");
            boolean drank = water.remove(player);
            if (drank) sanity = Math.min(level.theme.sanity(), sanity + WATER_RESTORES);
            sanity--;
            Maze maze = level.maze;
            notes.add(String.format("turn %d: %c %s %d,%d", turn, move.letter(), verb, maze.x(player), maze.y(player)));
            notes.add("sanity " + Escape.this.sanity);
            if (drank) notes.add("drank almond water");
            smiler.ifPresent(this::stalked);
            return notes.toString();
        }

        private String walked(backrooms.maze.Side side) {
            OptionalInt target = level.maze.through(player, side);
            if (target.isEmpty()) return "stays at";
            player = target.getAsInt();
            return "to";
        }

        private void stalked(int from) {
            int now = turn % 2 == 0 ? Smiler.stalk(level.maze, from, player) : from;
            smiler = OptionalInt.of(now);
            notes.add("smiler " + level.maze.distances(player)[now] + " away");
        }
    }

    public void play(String moves, Consumer<? super String> say) {
        for (char character : moves.toCharArray()) {
            Optional<Move> move = Move.typed(character);
            if (move.isEmpty()) continue;
            say.accept(new Turn(move.get()).taken());
            var ending = ending();
            if (ending != null) {
                say.accept(ending.told());
                return;
            }
        }
        say.accept(new Ending.Wandering(turn).told());
    }

    private Ending ending() {
        if (player == level.exit) return new Ending.Out(turn, level.theme.number() + 1);
        if (smiler.isPresent() && smiler.getAsInt() == player) return new Ending.Caught(turn);
        return sanity <= 0 ? new Ending.Lost(turn) : null;
    }

    @Override
    public List<String> rows() {
        return level.rows(player, smiler, water);
    }
}
