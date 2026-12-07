"""Field notes left by earlier wanderers, shown under --help."""

from __future__ import annotations

import textwrap
from collections.abc import Callable, Iterator
from contextlib import contextmanager
from functools import wraps

type Note = Callable[[], str]

_shelf: dict[str, Note] = {}
_read = 0


def note(title: str, *, level: int = 0) -> Callable[[Note], Note]:
    def shelve(write: Note) -> Note:
        @wraps(write)
        def signed() -> str:
            global _read
            _read += 1
            return f"[level {level}] {title}: {write()}"

        _shelf[title] = signed
        return signed

    return shelve


@note("almond water")
def almond_water() -> str:
    return "Drink it. It tastes of almonds, and the hum grows quieter for a while."


@note("smilers", level=1)
def smilers() -> str:
    return r"Teeth and eyes in the dark. Walk away\nslowly; it moves on every second step."


@note("exits", level=2)
def exits() -> str:
    # The words below sit in a string, where no reader should take them for code.
    return """Some say the exit hums at another pitch. Some say there is
    no exit, only the walls repeating def, class, and import."""


@contextmanager
def lamplight(width: int = 72) -> Iterator[Callable[[str], str]]:
    pages = 0

    def wrap(text: str) -> str:
        nonlocal pages
        pages += 1
        return textwrap.fill(" ".join(text.split()), width)

    try:
        yield wrap
    finally:
        assert pages <= len(_shelf), "no note is read twice by one lamp"


def epilog() -> str:
    with lamplight() as wrap:
        return "\n\n".join(wrap(write()) for _title, write in sorted(_shelf.items()))
