"""Xorshift32, the generator every noclip shares, so one seed draws the
same level in every language."""

from __future__ import annotations

MASK = 0xFFFF_FFFF
GOLDEN = 0x9E37_79B9


class Xorshift32:
    __slots__ = ("state",)

    def __init__(self, seed: int) -> None:
        self.state = ((seed ^ GOLDEN) & MASK) or 1

    def __repr__(self) -> str:
        return f"Xorshift32(state={self.state:#010x})"

    def next(self) -> int:
        x = self.state
        x ^= (x << 13) & MASK
        x ^= x >> 17
        x ^= (x << 5) & MASK
        self.state = x
        return x

    def below(self, bound: int, /) -> int:
        assert bound > 0, "a draw needs at least one choice"
        return self.next() % bound

    def choice[T](self, options: list[T]) -> T:
        return options[self.below(len(options))]
