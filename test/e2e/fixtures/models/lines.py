"""Makes each thing after much that makes nothing, where the runner could
lose count of the line. A thing's name is also in the line that makes it."""
from math import sin

import bpy

add = bpy.data.objects.new

for index in range(3000):
    first = index
    late = add("late in a loop", None) if index == 2500 else first
    third = late


def seldom(index, name=None):
    return sin(index) if name is None else add(name, None)


for index in range(3000):
    fourth = seldom(index)
fifth = seldom(0, "by a function called often")


def nested(level):
    inner = [nested(level - 1) for side in range(2)] if level else []
    crown = add("by the outermost call", None) if level == 9 else None
    after = len(inner)
    return after


nested(9)

for thing in bpy.data.objects:
    bpy.context.collection.objects.link(thing)
