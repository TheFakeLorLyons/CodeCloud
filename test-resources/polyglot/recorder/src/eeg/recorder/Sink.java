package eeg.recorder;

import java.io.PrintStream;

/** What a recording is written to, a line at a time. */
abstract class Sink {
    private final PrintStream out;

    Sink(PrintStream out) {
        this.out = out;
    }

    void line(String text) {
        out.println(text);
    }
}
