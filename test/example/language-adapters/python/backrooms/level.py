"""A level of the Backrooms: its theme, its exit, the almond water lying
about, and where the smiler waits, drawn as text."""

from __future__ import annotations

from dataclasses import dataclass, field
from enum import Enum

from . import maze as corridors
from .maze import START, Cell, Side
from .rng import Xorshift32


class Theme(Enum):
    LOBBY = (0, "The Lobby", "#", ".", 10)
    HABITABLE_ZONE = (1, "Habitable Zone", "%", ",", 8)
    PIPE_DREAMS = (2, "Pipe Dreams", "=", ":", 6)

    def __init__(self, number: int, title: str, wall: str, floor: str, sanity: int) -> None:
        self.number = number
        self.title = title
        self.wall = wall
        self.floor = floor
        self.sanity = sanity

    @classmethod
    def numbered(cls, number: int) -> Theme:
        if found := next((theme for theme in cls if theme.number == number), None):
            return found
        raise ValueError(f"no level {number} in these Backrooms")


GLYPHS = {"player": "@", "smiler": "S", "exit": "E", "water": "~"}


@dataclass
class Level:
    theme: Theme
    seed: int
    maze: corridors.Maze
    exit: Cell
    water: frozenset[Cell] = field(default_factory=frozenset)
    smiler: Cell | None = None

    @classmethod
    def generate(cls, seed: int, width: int, height: int, *, number: int = 0) -> Level:
        rng = Xorshift32(seed)
        maze = corridors.carve(width, height, rng)
        from_start = maze.distances(START)
        exit_cell = max(range(len(maze)), key=lambda cell: (from_start[cell], -cell))
        water: set[Cell] = set()
        for _ in range(max(1, len(maze) // 10)):
            while (cell := rng.below(len(maze))) in water or cell in (START, exit_cell):
                pass
            water.add(cell)
        threshold = (max(from_start) + 1) // 2
        candidates = [cell for cell, distance in enumerate(from_start)
                      if distance >= threshold and cell != exit_cell and cell not in water]
        return cls(theme=Theme.numbered(number),
                   seed=seed,
                   maze=maze,
                   exit=exit_cell,
                   water=frozenset(water),
                   smiler=rng.choice(candidates) if candidates else None)

    @property
    def banner(self) -> str:
        return (f"Level {self.theme.number}: {self.theme.title}, "
                f"seed {self.seed}, {self.maze.width} by {self.maze.height}")

    def summary(self) -> str:
        steps = self.maze.distances(START)[self.exit]
        mood = "lurking" if self.smiler is not None else "absent"
        return f"The exit is {steps} steps away. Almond water: {len(self.water)}. The smiler is {mood}."

    def draw(self, player: Cell = START, smiler: Cell | None = None,
             water: frozenset[Cell] | set[Cell] | None = None) -> list[str]:
        """The map as lines of text, with the player and smiler where they
        stand and the almond water still lying about."""
        maze, theme = self.maze, self.theme
        water = self.water if water is None else water
        rows = [[theme.wall] * (2 * maze.width + 1) for _ in range(2 * maze.height + 1)]
        for cell in range(len(maze)):
            x, y = maze.position(cell)
            rows[2 * y + 1][2 * x + 1] = (GLYPHS["player"] if cell == player
                                          else GLYPHS["smiler"] if cell == smiler
                                          else GLYPHS["exit"] if cell == self.exit
                                          else GLYPHS["water"] if cell in water
                                          else theme.floor)
            if maze.passages[cell] & Side.EAST:
                rows[2 * y + 1][2 * x + 2] = theme.floor
            if maze.passages[cell] & Side.SOUTH:
                rows[2 * y + 2][2 * x + 1] = theme.floor
        return ["".join(row) for row in rows]
