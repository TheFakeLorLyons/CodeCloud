package eeg.montage;

/** Where an electrode sits, and how its signal is scaled. */
public record Channel(String label, double gain) {
    public static final int COUNT = 8;

    public static Channel at(String label) {
        return new Channel(label, label.endsWith("z") ? 1.5 : 1);
    }

    public double scaled(int raw) {
        return raw * gain;
    }
}
