package backrooms;

import java.util.List;
import java.util.function.IntSupplier;

/**
 * Xorshift32, the generator every noclip shares, so one seed draws the same
 * level in every language.
 */
public final class Rng implements IntSupplier {
    private static final int GOLDEN = 0x9E37_79B9;

    private int state;

    public Rng(long seed) {
        state = (int) seed ^ GOLDEN;
        if (state == 0) state = 1;
    }

    /** The next 32 bits. Read them as unsigned. */
    @Override
    public int getAsInt() {
        state ^= state << 13;
        state ^= state >>> 17;
        state ^= state << 5;
        return state;
    }

    public int below(int bound) {
        return Integer.remainderUnsigned(getAsInt(), bound);
    }

    public <T> T choice(List<? extends T> options) {
        return options.get(below(options.size()));
    }
}
