"""The two commands: noclip prints a level, escape plays one."""

from __future__ import annotations

import argparse
import sys
from typing import Callable, Sequence

from . import notes
from .game import Escape
from .level import Level


def whole_number(low: int, high: int) -> Callable[[str], int]:
    def parse(text: str) -> int:
        if text.isascii() and text.isdigit() and low <= (number := int(text)) <= high:
            return number
        raise argparse.ArgumentTypeError(f"expected a whole number from {low} to {high}, not {text!r}")
    return parse


def parser_for(command: str, description: str) -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog=command, description=description, epilog=notes.epilog(),
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--seed", type=whole_number(0, 0xFFFFFFFF), default=0)
    parser.add_argument("--width", type=whole_number(1, 1000), default=8)
    parser.add_argument("--height", type=whole_number(1, 1000), default=5)
    parser.add_argument("--level", type=whole_number(0, 2), default=0)
    return parser


def level_from(arguments: argparse.Namespace) -> Level:
    return Level.generate(arguments.seed, arguments.width, arguments.height, number=arguments.level)


def noclip_main(argv: Sequence[str] | None = None) -> int:
    arguments = parser_for("noclip", "Prints a level of the Backrooms.").parse_args(argv)
    level = level_from(arguments)
    print(level.banner, *level.draw(smiler=level.smiler), level.summary(), sep="\n")
    return 0


def escape_main(argv: Sequence[str] | None = None) -> int:
    parser = parser_for("escape", "Walks a level of the Backrooms toward its exit.")
    parser.add_argument("--moves", help="w a s d to walk and x to wait; read from standard input when left out")
    arguments = parser.parse_args(argv)
    escape = Escape(level_from(arguments))
    print(escape.level.banner, *escape.draw(), sep="\n")
    try:
        moves = arguments.moves if arguments.moves is not None else sys.stdin.read()
    except KeyboardInterrupt:
        return 130
    for line in escape.play(moves):
        print(line)
    print(*escape.draw(), sep="\n")
    return 0
