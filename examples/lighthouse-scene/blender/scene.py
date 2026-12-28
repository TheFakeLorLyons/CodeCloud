"""A lighthouse on rocks in the sea."""
from rocks import rocks
from sea import sea
from shapes import loop
from tower import tower


def scene():
    loop(seconds=12)
    sea()
    rocks()
    tower(bottom=0.95)


scene()
