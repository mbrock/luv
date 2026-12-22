"""Blender -b --python build-robot.py. Rivet shares the gnome's bind skeleton and gait."""
import hashlib
import struct
from pathlib import Path

import bpy
from mathutils import Vector

root = Path(__file__).resolve().parent
bpy.ops.wm.read_factory_settings(use_empty=True)
scene = bpy.context.scene
ink = (.009, .021, .034)
steel = (.065, .11, .15)
shell = (.92, .84, .64)
orange = (1, .19, .018)
ice = (.04, 1, .94)
vertices = bytearray()
indices = []


def part(bone, color, x, y, z, w, h, d, radius):
    """Rounded hard-surface part in runtime axes, rigidly mounted to one bone."""
    bpy.ops.mesh.primitive_cube_add(size=1, location=(x, -z, y))
    obj = bpy.context.object
    obj.scale = (w, d, h)
    bpy.ops.object.transform_apply(location=False, rotation=False, scale=True)
    bevel = obj.modifiers.new("Fillet", 'BEVEL')
    bevel.width = radius
    bevel.segments = 5
    bpy.ops.object.modifier_apply(modifier=bevel.name)
    mat = bpy.data.materials.new("Enamel")
    mat.diffuse_color = (*color, 1)
    shader = mat.node_tree.nodes.get("Principled BSDF")
    shader.inputs["Base Color"].default_value = (*color, 1)
    if color == ice:
        shader.inputs["Emission Color"].default_value = (*ice, 1)
        shader.inputs["Emission Strength"].default_value = 2
    obj.data.materials.append(mat)
    mesh = obj.data
    offset = len(vertices) // 68
    for v in mesh.vertices:
        p = v.co + obj.location
        n = v.normal
        vertices.extend(struct.pack("<9f4I4f", p.x, p.z, -p.y, n.x, n.z, -n.y,
                                    *color, bone, 0, 0, 0, 1, 0, 0, 0))
    for tri in mesh.loop_triangles:
        indices.extend(offset + i for i in tri.vertices)


# Ceramic helmet, inset glass, twin phosphor eyes and a telescoping beacon.
part(2, shell, 0, 1.105, 0, .68, .449, .44, .115)
part(2, steel, 0, 1.105, .173, .623, .363, .141, .07)
part(2, ink, 0, 1.105, .2, .592, .332, .121, .06)
part(2, ice, 0, 1.023, .26, .067, .016, .012, .005)
part(2, steel, .19, 1.332, -.04, .11, .06, .11, .022)
part(2, ink, .19, 1.401, -.04, .029, .13, .029, .01)
part(2, orange, .19, 1.473, -.04, .104, .104, .104, .051)
part(2, ice, .19, 1.48, .007, .049, .049, .022, .01)
part(1, steel, 0, .87, 0, .188, .16, .17, .04)
part(1, orange, 0, .704, 0, .454, .312, .31, .073)
part(1, steel, 0, .715, .15, .24, .106, .036, .015)
for i in range(4):
    part(1, ice if i < 3 else ink, -.078+i*.052, .715, .17, .035, .066, .012, .005)
    part(1, ink, 0, .637+i*.043, -.155, .23, .019, .012, .005)
part(0, ink, 0, .53, 0, .365, .125, .24, .048)
for s, arm, leg in [(1, 5, 11), (-1, 8, 14)]:
    part(2, ice, s*.127, 1.127, .26, .067, .135, .023, .011)
    part(2, orange, s*.344, 1.084, 0, .086, .239, .231, .042)
    part(2, steel, s*.388, 1.084, 0, .024, .142, .14, .011)
    part(2, ice, s*.401, 1.084, 0, .009, .045, .078, .004)
    part(arm, steel, s*.273, .737, 0, .107, .212, .128, .05)
    part(arm, shell, s*.275, .787, 0, .155, .133, .188, .05)
    part(arm+1, orange, s*.313, .594, .02, .149, .166, .166, .04)
    part(arm+2, steel, s*.328, .493, .03, .14, .08, .125, .025)
    for finger in (-1, 1):
        part(arm+2, ink, s*.328+finger*.048, .441, .04, .048, .093, .11, .018)
    part(leg, steel, s*.15, .45, .05, .117, .221, .138, .05)
    part(leg+1, ink, s*.15, .34, .091, .16, .152, .158, .07)
    part(leg+1, shell, s*.15, .233, .04, .181, .199, .186, .047)
    part(leg+2, orange, s*.15, .101, .049, .218, .124, .316, .05)
    part(leg+2, ink, s*.15, .03, .049, .224, .06, .324, .025)

source = (root / "gnome.fmesh").read_bytes()
magic, nv, ni, bones, frames, stride = struct.unpack_from("<4s4If", source)
assert magic == b"FNT1" and bones == 17
header = struct.pack("<4s4If", magic, len(vertices)//68, len(indices), bones, frames, stride)
data = header + vertices + struct.pack(f"<{len(indices)}I", *indices) + source[24+68*nv+4*ni:]
(root / "robot.fmesh").write_bytes(data)
rig = (root / "gnome.rig").read_text().replace(hashlib.md5(source).hexdigest(),
                                               hashlib.md5(data).hexdigest())
(root / "robot.rig").write_text(rig.replace("agent/export-rig", "companions/build-robot"))

bpy.ops.object.camera_add(location=(1.65, -4, 1.85))
scene.camera = bpy.context.object
scene.camera.data.type = 'ORTHO'
scene.camera.data.ortho_scale = 1.04
scene.camera.rotation_euler = (Vector((0, 0, 1.035))-scene.camera.location).to_track_quat('-Z','Y').to_euler()
scene.world = bpy.data.worlds.new("Studio")
scene.world.color = (.45, .52, .65)
for location, power in [((-2, -3, 4), 240), ((2, 1, 3), 180)]:
    bpy.ops.object.light_add(type='AREA', location=location)
    light = bpy.context.object
    light.rotation_euler = (Vector((0, 0, 1))-light.location).to_track_quat('-Z','Y').to_euler()
    light.data.energy = power
    light.data.size = 3
scene.render.engine = 'CYCLES'
scene.cycles.samples = 32
scene.render.film_transparent = True
scene.render.resolution_x = scene.render.resolution_y = 56
scene.render.filepath = str(root / "portraits/robot.png")
bpy.ops.render.render(write_still=True)

# CLIM's PNG reader warns on Blender's EXIF and pixel offset chunks at compile time.
portrait = Path(scene.render.filepath)
png = portrait.read_bytes()
output = bytearray(png[:8])
i = 8
while i < len(png):
    end = i + 12 + int.from_bytes(png[i:i+4], "big")
    if png[i+4:i+8] not in (b"eXIf", b"oFFs"):
        output.extend(png[i:end])
    i = end
portrait.write_bytes(output)
