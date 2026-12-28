"""Mazes of the Backrooms' yellow rooms, and a game of escaping them."""

from importlib.metadata import PackageNotFoundError, version

from .game import Escape
from .level import Level, Theme
from .rng import Xorshift32

__all__ = ["Escape", "Level", "Theme", "Xorshift32"]

try:
    __version__ = version("backrooms-noclip")
except PackageNotFoundError:
    __version__ = "0.1.0"
