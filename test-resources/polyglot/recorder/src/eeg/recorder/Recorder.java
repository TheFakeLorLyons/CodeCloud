package eeg.recorder;

import eeg.montage.Channel;

/** Writes samples of one channel. */
public final class Recorder extends Sink {
    private final Channel channel = Channel.at("Cz");

    Recorder() {
        super(System.out);
    }

    void sample(int raw) {
        line(channel.label() + " " + channel.scaled(raw));
    }

    public static void main(String[] arguments) {
        var recorder = new Recorder();
        for (int raw = 0; raw < Channel.COUNT; raw++) recorder.sample(raw);
    }
}
