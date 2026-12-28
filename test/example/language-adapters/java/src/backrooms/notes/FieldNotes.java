package backrooms.notes;

import java.lang.reflect.Field;
import java.util.Arrays;
import java.util.Comparator;
import java.util.stream.Collectors;

/** Notes left by earlier wanderers, shown under --help. */
public final class FieldNotes {
    private static final int WIDTH = 72;

    @Found(level = 0)
    static final String ALMOND_WATER = """
        Drink it. It tastes of almonds, and the hum grows quieter for a while.
        """;

    // Code in a text block is only text: class Wall { } /* and no comment */
    @Found(level = 2, by = {"a plumber", "a \"cartographer\""})
    static final String EXITS = """
        Some say the exit hums at another pitch.
        Others hear only `import`, /* walls */, and // more "walls".
        """;

    @Found(level = 1)
    static final String SMILERS = "Teeth and eyes in the dark. " + "Walk away slowly; it moves on every second step.";

    private FieldNotes() {
    }

    /** By title, each as wide as a page. */
    public static String all() {
        record Note(int level, String title, String text) {
            String told() {
                return wrapped("[level " + level + "] " + title + ": " + text);
            }
        }
        Comparator<Note> byTitle = new Comparator<>() {
            @Override
            public int compare(Note one, Note other) {
                return one.title().compareTo(other.title());
            }
        };
        return Arrays.stream(FieldNotes.class.getDeclaredFields())
            .filter(field -> field.isAnnotationPresent(Found.class))
            .map(field -> new Note(field.getAnnotation(Found.class).level(), titleOf(field), textOf(field)))
            .sorted(byTitle)
            .map(Note::told)
            .collect(Collectors.joining("\n\n"));
    }

    private static String titleOf(Field field) {
        return field.getName().toLowerCase().replace('_', ' ');
    }

    private static String textOf(Field field) {
        try {
            return (String) field.get(null);
        } catch (IllegalAccessException error) {
            throw new AssertionError(error);
        }
    }

    private static String wrapped(String text) {
        StringBuilder lines = new StringBuilder();
        int column = 0;
        for (String word : text.strip().split("\\s+")) {
            boolean fits = column + 1 + word.length() <= WIDTH;
            if (column > 0) lines.append(fits ? ' ' : '\n');
            column = fits && column > 0 ? column + 1 + word.length() : word.length();
            lines.append(word);
        }
        return lines.toString();
    }
}
