# Noclip in Python

Python 3.12 or later, with only the standard library.

```sh
python3 noclip.py --seed 7
python3 escape.py --seed 7 --moves ssdddwdsssdwddwwwaaaaas
python3 -m backrooms --seed 2026 --level 1
```

| File | Shows |
| --- | --- |
| `noclip.py`, `escape.py` | Scripts with a shebang that import the package |
| `pyproject.toml` | The package's metadata and its two console scripts |
| `backrooms/__init__.py`, `__main__.py` | Re-exports with `__all__`, a version read in a `try`, and `python3 -m backrooms` |
| `backrooms/rng.py` | Two constants assigned at once, `__slots__`, a positional-only parameter, and a generic method in the 3.12 syntax |
| `backrooms/maze.py` | A `type` alias, an `IntFlag`, a `NamedTuple`, a dataclass, and generators with `yield from` |
| `backrooms/level.py` | An `Enum` with its own `__init__`, class methods, properties, and assignment expressions |
| `backrooms/game.py` | A generator that walks the moves through `match` with guards |
| `backrooms/entities/smiler.py` | A subpackage importing from its parent with `from ..maze` |
| `backrooms/notes.py` | A registry filled by a decorator, `global` and `nonlocal`, a context manager, and strings full of keywords |
| `backrooms/cli.py` | `argparse` with a type of its own for whole numbers in a range |
