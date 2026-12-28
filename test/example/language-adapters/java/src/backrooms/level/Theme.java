package backrooms.level;

import java.util.List;

/** What sets one level apart from the next. */
public record Theme(int number, String title, char wall, char floor, int sanity) {
    private static final List<Theme> ALL = List.of(
        new Theme(0, "The Lobby", '#', '.', 10),
        new Theme(1, "Habitable Zone", '%', ',', 8),
        new Theme(2, "Pipe Dreams", '=', ':', 6));

    public static final int DEEPEST = ALL.size() - 1;

    public Theme {
        if (sanity <= 0) throw new IllegalArgumentException("nobody stays sane in " + title);
    }

    public static Theme numbered(int number) {
        return ALL.get(number);
    }
}
