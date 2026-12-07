#!/usr/bin/env python3
"""Plays a level: python3 escape.py --seed 7 --moves ddssa"""

import sys

from backrooms.cli import escape_main

if __name__ == "__main__":
    sys.exit(escape_main(sys.argv[1:]))
