"""Escape: walking a level to its exit before the hum or the smiler
catches up. Each move is a letter, w a s d to walk and x to wait."""

from __future__ import annotations

from collections.abc import Iterable, Iterator
from dataclasses import dataclass, field

from .entities import stalk
from .level import Level
from .maze import START, Cell, Side

MOVES = {"w": Side.NORTH, "a": Side.WEST, "s": Side.SOUTH, "d": Side.EAST}
WAIT = "x"
WATER_RESTORES = 4


@dataclass
class Escape:
    level: Level
    player: Cell = START
    turn: int = 0
    sanity: int = field(init=False)
    water: set[Cell] = field(init=False)
    smiler: Cell | None = field(init=False)

    def __post_init__(self) -> None:
        self.sanity = self.level.theme.sanity
        self.water = set(self.level.water)
        self.smiler = self.level.smiler

    def draw(self) -> list[str]:
        return self.level.draw(self.player, self.smiler, self.water)

    def play(self, moves: Iterable[str]) -> Iterator[str]:
        """One line for every turn taken, then how the escape ended."""
        maze = self.level.maze
        for move in moves:
            if move not in MOVES and move != WAIT:
                continue
            self.turn += 1
            match move:
                case "x":
                    verb = "waits at"
                case _ if (target := maze.through(self.player, MOVES[move])) is not None:
                    self.player, verb = target, "to"
                case _:
                    verb = "stays at"
            notes: list[str] = []
            if self.player in self.water:
                self.water.discard(self.player)
                self.sanity = min(self.level.theme.sanity, self.sanity + WATER_RESTORES)
                notes.append("drank almond water")
            self.sanity -= 1
            if self.smiler is not None:
                if self.turn % 2 == 0:
                    self.smiler = stalk(maze, self.smiler, self.player)
                notes.append(f"smiler {maze.distances(self.player)[self.smiler]} away")
            x, y = maze.position(self.player)
            yield "; ".join([f"turn {self.turn}: {move} {verb} {x},{y}", f"sanity {self.sanity}", *notes])
            if (ending := self.ending()) is not None:
                yield ending
                return
        yield f"Still wandering after {self.turn} turns."

    def ending(self) -> str | None:
        if self.player == self.level.exit:
            return f"You noclip through the exit into Level {self.level.theme.number + 1} after {self.turn} turns."
        if self.smiler == self.player:
            return f"The smiler grins. Caught on turn {self.turn}."
        if self.sanity <= 0:
            return f"The hum drowns out your thoughts. Lost on turn {self.turn}."
        return None
