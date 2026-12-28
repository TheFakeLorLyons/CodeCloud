package backrooms.cli;

/** The command line asks for something the command can't do. */
class UsageException extends RuntimeException {
    private static final long serialVersionUID = 1L;

    UsageException(String message, Object... parts) {
        super(message.formatted(parts));
    }
}
