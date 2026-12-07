"""The smiler, which closes in one cell at a time along the shortest way."""

from ..maze import Cell, Maze


def stalk(maze: Maze, smiler: Cell, prey: Cell) -> Cell:
    distance = maze.distances(prey)
    if distance[smiler] == 0:
        return smiler
    return next(other for other in maze.exits(smiler) if distance[other] == distance[smiler] - 1)
