package backrooms.cli;

import backrooms.level.Level;
import java.io.IOException;

/** Plays a level: java -cp build backrooms.cli.Escape --seed 7 --moves ddssa */
public final class Escape {
    public static void main(String[] arguments) throws IOException {
        System.exit(Options.statusOf("escape", arguments, Escape::play));
    }

    /** This class shares its name with the game it plays, which goes by its whole one. */
    private static void play(Options options) throws IOException {
        Level level = options.level();
        backrooms.game.Escape escape = new backrooms.game.Escape(level);
        System.out.println(level.banner());
        System.out.println(escape.drawn());
        String moves = options.moves() != null ? options.moves() : new String(System.in.readAllBytes());
        escape.play(moves, System.out::println);
        System.out.println(escape.drawn());
    }
}
