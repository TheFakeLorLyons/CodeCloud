"""The shapes, paint, and movement everything here is made from."""
from math import pi

import bpy
from mathutils import Matrix, Vector, noise


def painted(thing, color, glow=0.0, roughness=0.8, opacity=1.0):
    material = bpy.data.materials.new(thing.name)
    material.use_nodes = True
    surface = material.node_tree.nodes["Principled BSDF"]
    surface.inputs["Base Color"].default_value = (*color, 1.0)
    surface.inputs["Roughness"].default_value = roughness
    surface.inputs["Emission Color"].default_value = (*color, 1.0)
    surface.inputs["Emission Strength"].default_value = glow
    if opacity < 1:
        surface.inputs["Alpha"].default_value = opacity
        material.blend_method = "BLEND"
    thing.data.materials.append(material)
    return thing


# Shapes

def drum(name, radius, top_radius, height, bottom):
    bpy.ops.mesh.primitive_cone_add(vertices=48, radius1=radius, radius2=top_radius,
                                    depth=height, location=(0, 0, bottom + height / 2))
    thing = bpy.context.object
    thing.name = name
    return thing


def boulder(name, place, size, seed, roughness=0.35):
    """A ball pushed in and out until it looks like stone."""
    bpy.ops.mesh.primitive_ico_sphere_add(subdivisions=3, location=place)
    thing = bpy.context.object
    thing.name = name
    for point in thing.data.vertices:
        bump = noise.noise(point.co * 1.6 + Vector((seed * 7.3, 0, 0)))
        point.co *= 1 + roughness * bump
    thing.scale = size
    return thing


def cone_of_light(name, length, width, height, color, watts=4000):
    """A beam to see, and the light in it."""
    bpy.ops.object.light_add(type="SPOT", location=(0, 0, height))
    light = bpy.context.object
    light.data.color, light.data.energy = color, watts
    light.data.spot_size, light.data.spot_blend = 0.4, 0.8
    bpy.ops.mesh.primitive_cone_add(vertices=32, radius1=width, radius2=0.15, depth=length, end_fill_type="NOTHING")
    beam = bpy.context.object
    beam.name = name
    # A cone points up from its middle, and a light shines down.
    beam.data.transform(Matrix.Translation((0, 0, -length / 2)))
    fading = beam.data.color_attributes.new("fading", "FLOAT_COLOR", "POINT")
    for point, shade in zip(beam.data.vertices, fading.data):
        shade.color = (1, 1, 1, 1 + point.co.z / length)
    light.parent = beam
    light.location = (0, 0, 0)
    beam.location = (0, 0, height)
    beam.rotation_euler = (pi / 2 - 0.12, 0, 0)
    return painted(beam, color, glow=1.0, opacity=0.12)


# Movement

def loop(seconds):
    """How long the scene takes to come back to where it began."""
    bpy.context.preferences.edit.keyframe_new_interpolation_type = "LINEAR"
    scene = bpy.context.scene
    scene.frame_start, scene.frame_end = 0, round(seconds * scene.render.fps)


def turning(thing, turns=1):
    """Around the upright line through it, once or more in a loop."""
    scene = bpy.context.scene
    quarters = 4 * turns
    for quarter in range(quarters + 1):
        thing.rotation_euler.z = quarter * pi / 2
        thing.keyframe_insert("rotation_euler", frame=scene.frame_end * quarter / quarters)
    return thing


def moving_surface(name, width, steps, height_at, moments=16):
    """A sheet whose height is `height_at(x, y, turn)`. Blender blends from
    each of the `moments` in a loop to the next."""
    spots = [width * (step / steps - 0.5) for step in range(steps + 1)]
    flat = [(x, y) for y in spots for x in spots]
    row = steps + 1
    squares = [(at, at + 1, at + row + 1, at + row)
               for line in range(steps) for at in range(line * row, line * row + steps)]
    mesh = bpy.data.meshes.new(name)
    mesh.from_pydata([(x, y, 0) for x, y in flat], [], squares)
    mesh.shade_smooth()
    thing = bpy.data.objects.new(name, mesh)
    bpy.context.collection.objects.link(thing)
    thing.shape_key_add(name="flat")
    length = bpy.context.scene.frame_end
    for moment in range(moments):
        turn = 2 * pi * moment / moments
        shape = thing.shape_key_add(name=f"moment {moment}")
        shape.data.foreach_set("co", [part for x, y in flat for part in (x, y, height_at(x, y, turn))])
        for near in (moment - 1, moment, moment + 1):
            shape.value = float(near == moment)
            shape.keyframe_insert("value", frame=length * near / moments)
        if moment == 0:
            shape.value = 0.0
            shape.keyframe_insert("value", frame=length * (moments - 1) / moments)
            shape.value = 1.0
            shape.keyframe_insert("value", frame=length)
    return thing
