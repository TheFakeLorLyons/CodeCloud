package backrooms.cli;

import java.io.IOException;

/** Prints a level: java -cp build backrooms.cli.Noclip --seed 7 */
public final class Noclip {
    public static void main(String... arguments) throws IOException {
        System.exit(Options.statusOf("noclip", arguments, options -> print(options)));
    }

    private static void print(Options options) {
        var level = options.level();
        System.out.println(level.banner());
        System.out.println(level);
        System.out.println(level.summary());
    }
}
