"""CodeCloud runs this in Blender to turn a script's scene into a model for
the cloud, whose parts name the code behind them.

    blender --background --python blender.py -- FOLDER SCRIPT MODEL

It builds at once, and again for each line it reads. Closing its input ends
it. Each build prints one line, ANSWER and then JSON: the project's files it
"read" with the time each had then, and what went wrong as "problem", with
the "path" and "line" when that is in the project."""
import json
import os
import runpy
import sys
import threading
import time
import traceback

import bpy

ANSWER = "codecloud: "
OPENED = {}
WRITTEN = set()
CHANGED = {}


def saved_at(path):
    """In whole milliseconds, or None without such a file."""
    try:
        return os.stat(path).st_mtime_ns // 1000000
    except OSError:
        return None


def note_files(event, arguments):
    """What Python reads, by the time it has then, and what it writes. For
    sys.addaudithook."""
    if event == "open" and isinstance(arguments[0], str):
        path = os.path.abspath(arguments[0])
        if arguments[2] & (os.O_WRONLY | os.O_RDWR):
            WRITTEN.add(path)
        else:
            OPENED.setdefault(path, saved_at(path))
    elif event == "os.rename":
        WRITTEN.add(os.path.abspath(os.fsdecode(arguments[1])))


def last_line(code):
    """Of a function, with those written inside it."""
    inner = [last_line(constant) for constant in code.co_consts if hasattr(constant, "co_lines")]
    return max([line for *_, line in code.co_lines() if line] + inner)


class Watcher:
    """Follows the project's code while a script runs, called by `follow`.
    Each new object is told the lines that made it, innermost first, and in
    the end the functions that ran for it, such as one that shapes a wave.
    Code that makes nothing for a while is only there to calculate, and is
    followed no further, since following is slow."""

    calls_followed = 50
    lines_followed = 20000

    def __init__(self, name_in_project):
        self.name_in_project = name_in_project
        self.names = {}
        self.latest = None
        self.known = set()
        self.made = {}
        self.call_counts = {}
        self.line_counts = {}
        self.latest_callers = {}
        self.called_at = {}
        self.called_beside = {}
        self.listen_again = lambda: None

    def name_of(self, frame):
        file_name = frame.f_code.co_filename
        if file_name not in self.names:
            self.names[file_name] = self.name_in_project(file_name)
        return self.names[file_name]

    def in_project(self, frame):
        """The frame, or the nearest one behind it that runs our code."""
        while frame and not self.name_of(frame):
            frame = frame.f_back
        return frame

    def note_new_objects(self):
        """Whatever is new was made by the line that ran last."""
        if len(bpy.data.objects) == len(self.known) or not self.latest:
            return
        frame, line = self.latest
        maker = frame
        running = []
        while frame:
            running.append((frame.f_code, f"{self.name_of(frame)}:{line}"))
            frame = self.in_project(frame.f_back)
            line = frame and frame.f_lineno
        for code, _place in running:
            self.call_counts[code] = self.line_counts[code] = 0
        # What the maker calls before and after, until it makes another.
        before = self.called_beside.get(maker, {})
        after = self.called_beside[maker] = {}
        lines = [place for _code, place in running]
        self.made.setdefault(tuple(lines), (running, before, after))
        objects = {thing.as_pointer(): thing for thing in bpy.data.objects}
        for pointer in objects.keys() - self.known:
            objects[pointer]["made_by"] = lines
        self.known = set(objects)
        self.listen_again()

    def note_call(self, frame):
        caller = self.in_project(frame.f_back)
        if caller:
            at_line = self.called_at.setdefault((caller.f_code, f"{self.name_of(caller)}:{caller.f_lineno}"), {})
            at_line[frame.f_code] = self.name_of(frame)
            if caller.f_trace:
                self.called_beside.setdefault(caller, {})[frame.f_code] = self.name_of(frame)

    def __call__(self, frame, event, _argument):
        code = frame.f_code
        if event == "call":
            caller = (frame.f_back, frame.f_back and frame.f_back.f_lineno)
            often = self.call_counts.get(code, 0) >= self.calls_followed
            if often and self.latest_callers.get(code) == caller:
                return None
            if not self.name_of(frame):
                return None
            self.latest_callers[code] = caller
            self.note_call(frame)
            self.call_counts[code] = self.call_counts.get(code, 0) + 1
            if often:
                return None
        elif event == "line":
            self.line_counts[code] = self.line_counts.get(code, 0) + 1
            if self.line_counts[code] > self.lines_followed:
                frame.f_trace_lines = False
        self.note_new_objects()
        now = frame
        if event == "return":
            self.called_beside.pop(frame, None)
            now = self.in_project(frame.f_back)
        self.latest = now and (now, now.f_lineno)
        return self

    def functions_for(self, running, before, after):
        """{code: place}. A running function counts for the line it is at,
        and another with all it calls."""
        calls = {}
        for (code, _place), callees in self.called_at.items():
            calls.setdefault(code, {}).update(callees)
        found = {}
        waiting = [before, after, *(self.called_at.get(place, {}) for place in running)]
        while waiting:
            for code, name in waiting.pop().items():
                if code not in found:
                    found[code] = f"{name}:{code.co_firstlineno}-{last_line(code)}"
                    if code not in dict(running):
                        waiting.append(calls.get(code, {}))
        return found

    def finish(self):
        self.note_new_objects()
        for thing in bpy.data.objects:
            if tuple(thing.get("made_by", ())) in self.made:
                functions = self.functions_for(*self.made[tuple(thing["made_by"])])
                thing["shaped_by"] = [place for code, place in functions.items() if not code.co_name.startswith("<")]


def follow(watcher):
    """Has Python tell the watcher what runs. Returns what ends it.
    sys.settrace tells of every call, and a sea calls its waves 85,000
    times. Since Python 3.12 a function that isn't followed can rest, until
    the line that calls it is done or something is made. A line that is
    followed never rests, or what it makes would count for the next one."""
    if not hasattr(sys, "monitoring"):
        sys.settrace(watcher)
        return lambda: sys.settrace(None)
    monitoring, events = sys.monitoring, sys.monitoring.events
    tool = 4  # One of the numbers Python leaves to anyone.
    patience = 500
    thread = threading.get_ident()
    calls = {}
    followed = {}
    resting_from = {}
    calling_themselves = set()

    def listen_again():
        resting_from.clear()
        calling_themselves.clear()
        monitoring.restart_events()

    def called(code, _offset):
        frame = sys._getframe(1)
        if not watcher.name_of(frame):
            return monitoring.DISABLE
        if threading.get_ident() != thread:
            return None
        monitoring.set_local_events(tool, code, events.LINE | events.PY_RETURN | events.PY_YIELD)
        frame.f_trace = watcher(frame, "call", None)
        if frame.f_trace:
            followed.setdefault(code, set()).add(frame)
            return None
        calls[code] = calls.get(code, 0) + 1
        if calls[code] % patience:
            return None
        caller = watcher.in_project(frame.f_back)
        if caller:
            resting_from[caller] = caller.f_lineno
        return monitoring.DISABLE

    def at_line(code, line):
        frame = sys._getframe(1)
        if resting_from.get(frame, line) != line:
            listen_again()
        if frame.f_trace and frame.f_trace_lines:
            watcher(frame, "line", None)
            return None
        # Further out, the same function can be followed.
        if not frame.f_trace and followed.get(code):
            calling_themselves.add(code)
        return monitoring.DISABLE

    def left(code, _offset, _value):
        frame = sys._getframe(1)
        if frame in resting_from:
            listen_again()
        if frame.f_trace:
            followed[code].discard(frame)
            watcher(frame, "return", None)
        elif calling_themselves and frame.f_back and frame.f_back.f_trace:
            listen_again()

    listeners = {events.PY_START: called, events.PY_RESUME: called, events.LINE: at_line,
                 events.PY_RETURN: left, events.PY_YIELD: left, events.PY_UNWIND: left}
    monitoring.use_tool_id(tool, "codecloud")
    for event, listener in listeners.items():
        monitoring.register_callback(tool, event, listener)
    monitoring.set_events(tool, events.PY_START | events.PY_RESUME | events.PY_UNWIND)
    watcher.listen_again = listen_again

    def end():
        monitoring.set_events(tool, 0)
        for event in listeners:
            monitoring.register_callback(tool, event, None)
        monitoring.free_tool_id(tool)
    return end


def problem_of(error, name_in_project):
    """With the innermost place that is in the project."""
    words = error.msg if isinstance(error, SyntaxError) else error
    problem = {"problem": f"{type(error).__name__}: {words}"}
    places = [(entry.filename, entry.lineno) for entry in traceback.extract_tb(error.__traceback__)]
    if isinstance(error, SyntaxError):
        places.append((error.filename or "", error.lineno))
    for file_name, line in places:
        if name_in_project(file_name):
            problem.update(path=name_in_project(file_name), line=line)
    return problem


def export(path):
    # Blender can't export shape keys, which move a surface, together with
    # modifiers.
    has_shape_keys = any(getattr(thing.data, "shape_keys", None) for thing in bpy.data.objects)
    wanted = {
        "export_extras": True,
        # A shape that only cuts others is hidden from Blender's renders.
        "use_renderable": True,
        "export_lights": True,
        "export_apply": not has_shape_keys,
        "export_animation_mode": "SCENE",
        "export_frame_step": 2,
        # Watts as Blender's own renderers show them, not as a camera would.
        "export_import_convert_lighting_mode": "COMPAT",
        # Painted colors count without a node that reads them.
        "export_vertex_color": "ACTIVE",
    }
    options = bpy.ops.export_scene.gltf.get_rna_type().properties

    def known(name, value):
        """Not every version of Blender has them all."""
        return name in options and (options[name].type != "ENUM" or value in options[name].enum_items)

    bpy.ops.export_scene.gltf(filepath=path, **{name: value for name, value in wanted.items() if known(name, value)})


def time_read(path, started):
    """The time of the file that this build read, so that a later one is
    news. What the script itself wrote never is. For a file that Blender read
    and that has changed since `started`, it can't be told: None."""
    left = saved_at(path)
    # A file's time can lag behind the clock by this many milliseconds.
    lag = 20
    read = left if path in WRITTEN else OPENED.get(path, left if left < 1000 * started - lag else None)
    # A file that changes in build after build is one that the script writes
    # through something other than Python. It would be news forever.
    patience = 5 if path in OPENED else 1
    CHANGED[path] = 0 if read == left else CHANGED.get(path, 0) + 1
    return read if CHANGED[path] <= patience else left


def build(folder, script, model):
    def name_in_project(file_name):
        path = os.path.abspath(file_name)
        apart = "site-packages" in path or "__pycache__" in path
        if path.startswith(folder + os.sep) and not apart and os.path.exists(path):
            return os.path.relpath(path, folder).replace(os.sep, "/")

    def modules():
        return {name: module.__file__ for name, module in list(sys.modules.items())
                if getattr(module, "__file__", None) and name_in_project(module.__file__)}

    # A changed module is read again.
    for name in modules():
        del sys.modules[name]
    bpy.ops.wm.read_factory_settings(use_empty=True)
    started = time.time()
    OPENED.clear()
    WRITTEN.clear()
    watcher = Watcher(name_in_project)
    answer = {}
    try:
        end = follow(watcher)
        try:
            runpy.run_path(script, run_name="__main__")
        except SystemExit as ended:
            # sys.exit(main()) ends a script where all went well too.
            if ended.code:
                raise
        finally:
            end()
        watcher.finish()
        # Whoever reads the model never finds half of one.
        unfinished = f"{model}.{os.getpid()}.glb"
        export(unfinished)
        os.replace(unfinished, model)
    except (Exception, SystemExit) as error:
        answer = problem_of(error, name_in_project)
    linked = [bpy.path.abspath(data.filepath) for data in [*bpy.data.images, *bpy.data.libraries] if data.filepath]
    paths = {os.path.abspath(path) for path in [script, *modules().values(), *linked, *OPENED, *WRITTEN]}
    ours = [path for path in paths if os.path.isfile(path) and name_in_project(path)]
    return {"read": {name_in_project(path): time_read(path, started) for path in ours}, **answer}


def main():
    folder, script, model = (os.path.abspath(path) for path in sys.argv[sys.argv.index("--") + 1:])
    sys.dont_write_bytecode = True
    sys.addaudithook(note_files)
    sys.path.insert(0, os.path.dirname(script))
    while True:
        started = time.time()
        answer = build(folder, script, model)
        print(ANSWER + json.dumps({**answer, "seconds": round(time.time() - started, 2)}), flush=True)
        if not sys.stdin.readline():
            break


main()
