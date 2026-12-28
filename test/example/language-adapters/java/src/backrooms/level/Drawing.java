package backrooms.level;

import java.util.List;

/** Anything drawn as rows of characters. */
@FunctionalInterface
public interface Drawing {
    char WANDERER = '@', SMILER = 'S', EXIT = 'E', WATER = '~';

    List<String> rows();

    default String drawn() {
        return String.join("\n", rows());
    }
}
