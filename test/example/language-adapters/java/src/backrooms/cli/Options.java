package backrooms.cli;

import backrooms.level.Level;
import backrooms.level.Theme;
import backrooms.notes.FieldNotes;
import java.io.IOException;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.Map;

/** What both commands take on the command line. */
record Options(boolean help, Map<String, Long> numbers, String moves) {
    /** The whole numbers an option takes, both ends included. */
    private record Bounds(long low, long high, long preset) {
        boolean hold(long number) {
            return low <= number && number <= high;
        }
    }

    private static final Map<String, Bounds> BOUNDS = new LinkedHashMap<>();

    static {
        BOUNDS.put("--seed", new Bounds(0, 0xFFFF_FFFFL, 0));
        BOUNDS.put("--width", new Bounds(1, 1000, 8));
        BOUNDS.put("--height", new Bounds(1, 1000, 5));
        BOUNDS.put("--level", new Bounds(0, Theme.DEEPEST, 0));
    }

    interface Command {
        void run(Options options) throws IOException;
    }

    /** Runs a command. Its exit status is 2 after a usage error, which this reports. */
    static int statusOf(String name, String[] arguments, Command command) throws IOException {
        try {
            Options options = parsed(arguments, "escape".equals(name));
            if (options.help) System.out.println(usage(name) + "\n\n" + FieldNotes.all());
            else command.run(options);
            return 0;
        } catch (UsageException error) {
            System.err.println(error.getMessage());
            return 2;
        }
    }

    private static Options parsed(String[] arguments, boolean takesMoves) {
        Map<String, Long> numbers = new HashMap<>();
        BOUNDS.forEach((name, bounds) -> numbers.put(name, bounds.preset()));
        boolean help = false;
        String moves = null;
        for (int index = 0; index < arguments.length; index++) {
            switch (arguments[index]) {
                case "--help", "-h" -> help = true;
                case "--moves" -> {
                    if (!takesMoves) throw new UsageException("unknown option --moves");
                    moves = valueAfter(arguments, index++);
                }
                case String name when BOUNDS.containsKey(name) -> numbers.put(name, whole(name, valueAfter(arguments, index++)));
                case String name -> throw new UsageException("unknown option %s", name);
            }
        }
        return new Options(help, numbers, moves);
    }

    private static String valueAfter(String[] arguments, int index) {
        if (index + 1 < arguments.length) return arguments[index + 1];
        throw new UsageException("%s takes a value", arguments[index]);
    }

    private static long whole(String name, String text) {
        Bounds bounds = BOUNDS.get(name);
        long number = text.matches("\\d{1,18}") ? Long.parseLong(text) : -1;
        if (bounds.hold(number)) return number;
        throw new UsageException("%s takes a whole number from %d to %d", name, bounds.low, bounds.high);
    }

    private static String usage(String name) {
        return "usage: " + name + " [--seed N] [--width W] [--height H] [--level 0|1|2]" + (name.equals("escape") ? " [--moves wasdx]" : "");
    }

    Level level() {
        return Level.seeded(numbers.get("--seed"))
            .sized(numbers.get("--width").intValue(), numbers.get("--height").intValue())
            .on(numbers.get("--level").intValue())
            .build();
    }
}
