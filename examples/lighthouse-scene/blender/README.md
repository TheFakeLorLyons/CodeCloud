# The lighthouse

A lighthouse on rocks in the sea, built by five short Python files and standing in the cloud of its own code. The waves move and the beam turns, twelve seconds to a loop.

1. Install [Blender](https://www.blender.org/download/), 4.0 or newer.
2. Run **CodeCloud: Open the Lighthouse Example** in VS Code, and choose a folder for a copy of your own. In a checkout of CodeCloud, open this folder and run **CodeCloud: Enter Cloud View**.
3. Allow Blender to run `scene.py`. VS Code asks once.

To seat it in the cloud of a larger project, name it in that project's `codecloud.cld`:

```clojure
{:models ["examples/lighthouse-scene/blender/scene.py"]}
```

| File | Makes |
| --- | --- |
| `scene.py` | The whole, and how long its loop is |
| `tower.py` | The bands, balcony, lamp, roof, and beam |
| `rocks.py` | The great rock and those around it |
| `sea.py` | The water, from the one function `waves` |
| `shapes.py` | What the others are made with |

Things to try:

- Click the lamp. The lines that made it are marked. Double-click it, and its page comes up beside the tower.
- Rest the pointer on `waves` in `sea.py`, and the sea lights up.
- Change `0.10` to `0.4` in `waves` and save, and the sea gets rough.
- Make a mistake. The lighthouse stays, and VS Code marks the line.
- Take the `;;` away from `:commands` in `codecloud.cld`. The right-click menu of a page can then open the scene in Blender's own window.

The folder above is the scene, and this one the program that makes it, so a version for another program can stand beside it.
