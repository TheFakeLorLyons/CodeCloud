# Makers

A model in the cloud is a glTF file, `.glb` or `.gltf`. A **maker** is a program that makes one from code, and `:models` in the cloud file says which scripts to make models of. Blender is the maker of `.py` files, through [blender.py](blender.py) here. Any other program can be one:

```clojure
{:models ["scene.py"
          {:file "scene.mjs" :run ["node" "tools/build-scene.mjs"]}]}
```

CodeCloud starts it in the cloud's folder with three more arguments, all absolute paths: that folder, the script, and the model to write. The first time, VS Code asks whether it may run.

## What a maker does

The least it can do is write the model and exit. CodeCloud then starts it again for each save of the script, or of a file in the same folder with the same extension. When it exits with an error, the last line it printed is shown.

One that is slow to start can stay open. It builds once when it starts and again for each line on its input, and ends when its input does. After each build it prints one line, `codecloud: ` and then JSON:

```
codecloud: {"read": ["scene.py", "tower.py"]}
codecloud: {"read": ["scene.py"], "problem": "NameError: name 'drums' is not defined", "path": "tower.py", "line": 13}
```

| Key | Meaning |
| --- | --- |
| `read` | Files the build read, relative to the folder. A save of any of them builds again, so leave out those it writes. Better is an object with the time each file had when it was read, in whole milliseconds, as `{"scene.py": 1766818812345}`. Then only a later save builds again, one made during a build isn't missed, and files it writes may be among them, with the time it left them |
| `problem` | What went wrong. The last model stays |
| `path`, `line` | Where, counted from one, so that VS Code marks the line |

After ten minutes without a build CodeCloud ends its input, and the next save starts it again.

## Which code made a part

A node of the model is a part when it has `made_by` in its glTF `extras`. A click on it then marks the lines, and the pointer on a line lights up what it made.

```json
{"name": "lamp", "mesh": 7,
 "extras": {"made_by": ["shapes.py:26", "tower.py:14", "scene.py:12"],
            "shaped_by": ["tower.py:7-16", "shapes.py:25-30"]}}
```

| Extra | Meaning |
| --- | --- |
| `made_by` | The lines running when it was made, innermost first |
| `shaped_by` | The first and last lines of the functions that ran for it, such as one that shapes a wave. A line that made nothing lights up the parts of the smallest one around it |

`blender.py` finds both by following the script as it runs, so scripts for Blender need nothing for it. In JavaScript, `new Error().stack` has the lines of `made_by`.

The model is in meters, and CodeCloud sets its size to suit the cloud. Animations in it play together, over and over. A flat part far wider than the rest, such as a sea, is the ground: it fades into the sky at its rim, and the view doesn't make room for it.

## Another maker for everyone

An entry in `makers` in `codecloud.model.makers` names its program, the extensions it takes, and where installers put it. [boxes.mjs](../test/e2e/fixtures/models/boxes.mjs) is a whole maker in 40 lines.
