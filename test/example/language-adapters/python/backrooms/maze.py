"""Level 0's corridors: a grid of cells carved into a maze by a walk that
backs up at dead ends, then opened into rooms."""

from __future__ import annotations

from collections import deque
from dataclasses import dataclass, field
from enum import IntFlag
from typing import Iterator, NamedTuple

from .rng import Xorshift32

type Cell = int

START: Cell = 0


class Side(IntFlag):
    NORTH = 1
    EAST = 2
    SOUTH = 4
    WEST = 8

    @property
    def opposite(self) -> Side:
        # Two places along the four bits, wrapping around.
        return Side(((self << 2) | (self >> 2)) & 0b1111)


class Step(NamedTuple):
    side: Side
    dx: int
    dy: int


# Every walk, draw, and search goes north, east, south, west, in that order.
STEPS: tuple[Step, ...] = (
    Step(Side.NORTH, 0, -1),
    Step(Side.EAST, 1, 0),
    Step(Side.SOUTH, 0, 1),
    Step(Side.WEST, -1, 0),
)


@dataclass
class Maze:
    width: int
    height: int
    passages: list[int] = field(default_factory=list)

    def __post_init__(self) -> None:
        self.passages = self.passages or [0] * (self.width * self.height)

    def __len__(self) -> int:
        return self.width * self.height

    def position(self, cell: Cell) -> tuple[int, int]:
        return cell % self.width, cell // self.width

    def neighbor(self, cell: Cell, step: Step) -> Cell | None:
        x, y = self.position(cell)
        nx, ny = x + step.dx, y + step.dy
        inside = 0 <= nx < self.width and 0 <= ny < self.height
        return ny * self.width + nx if inside else None

    def neighbors(self, cell: Cell) -> Iterator[tuple[Step, Cell]]:
        for step in STEPS:
            if (other := self.neighbor(cell, step)) is not None:
                yield step, other

    def open(self, cell: Cell, step: Step) -> None:
        other = self.neighbor(cell, step)
        assert other is not None, f"no cell beyond {self.position(cell)} to the {step.side.name}"
        self.passages[cell] |= step.side
        self.passages[other] |= step.side.opposite

    def through(self, cell: Cell, side: Side) -> Cell | None:
        """The cell beyond `side` of `cell` when a passage leads there."""
        step = next(step for step in STEPS if step.side is side)
        return self.neighbor(cell, step) if self.passages[cell] & side else None

    def exits(self, cell: Cell) -> Iterator[Cell]:
        yield from (other for step, other in self.neighbors(cell) if self.passages[cell] & step.side)

    def distances(self, origin: Cell) -> list[int]:
        found = [-1] * len(self)
        found[origin] = 0
        queue = deque([origin])
        while queue:
            cell = queue.popleft()
            for other in self.exits(cell):
                if found[other] < 0:
                    found[other] = found[cell] + 1
                    queue.append(other)
        return found


def carve(width: int, height: int, rng: Xorshift32) -> Maze:
    maze = Maze(width, height)
    visited = {START}
    trail = [START]
    while trail:
        current = trail[-1]
        options = [(step, other) for step, other in maze.neighbors(current) if other not in visited]
        if not options:
            trail.pop()
            continue
        step, other = rng.choice(options)
        maze.open(current, step)
        visited.add(other)
        trail.append(other)
    for _ in range(max(1, len(maze) // 6)):
        cell, step = rng.below(len(maze)), STEPS[rng.below(4)]
        if maze.neighbor(cell, step) is not None:
            maze.open(cell, step)
    return maze
