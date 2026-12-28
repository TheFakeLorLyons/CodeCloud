"""The rocks the lighthouse stands on, and those around it."""
from math import cos, pi, sin
from random import Random

from shapes import boulder, painted

STONE, WET_STONE = (0.16, 0.14, 0.13), (0.07, 0.07, 0.08)


def rocks(around=11, seed=4):
    """Another `seed` is another shore."""
    painted(boulder("the great rock", (0, 0, -0.35), (3.1, 2.7, 1.55), seed, roughness=0.22), STONE)
    luck = Random(seed)
    for index in range(around):
        angle = 2 * pi * (index + luck.uniform(-0.3, 0.3)) / around
        away = luck.uniform(3.0, 5.2)
        size = luck.uniform(0.35, 1.0)
        place = (away * cos(angle), away * sin(angle), luck.uniform(-0.25, 0.05))
        painted(boulder(f"rock {index}", place, (size, size * 0.8, size * 0.9), seed + index), WET_STONE, roughness=0.4)
