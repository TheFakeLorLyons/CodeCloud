"""The water."""
from math import sin

from shapes import moving_surface, painted

DEEP = (0.01, 0.12, 0.17)


def waves(x, y, turn):
    """The water's height. `turn` goes from 0 to a full turn as the scene
    loops, so a wave needs a whole number of them to end where it began."""
    return (0.10 * sin(0.9 * x + 0.4 * y - turn)
            + 0.07 * sin(1.7 * y - 0.6 * x + 2 * turn)
            + 0.03 * sin(2.6 * x + 2.3 * y - 3 * turn))


def sea(width=60, steps=72):
    painted(moving_surface("sea", width, steps, waves), DEEP, roughness=0.12)
