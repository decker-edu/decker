"""
Renders the Death Star videos for the starwars plugin (see starwars.js): the
battle station as a shaded sphere with surface panels, an equatorial trench
and a dish in the northern hemisphere, lit from the upper left, turning once
around its (slightly tilted) axis, on a transparent background. The frames
are encoded by ffmpeg as seamless loops with alpha channel:

  deathstar.webm   VP9 (Chrome, Firefox)
  deathstar.mov    HEVC (Safari; needs macOS for the VideoToolbox encoder)

written to the plugin folder ../support/plugins/starwars.

The frames are kept in deathstar-frames in the temporary folder, so the
videos can be encoded again (e.g., with other settings) without rendering.
Rendering uses the GPU (Metal, CUDA, OptiX, HIP or oneAPI) if there is one.

Usage (Blender 4.2 or newer, ffmpeg):

    blender -b -P make-deathstar.py                    # render, encode
    blender -b -P make-deathstar.py -- encode          # encode only
    blender -b -P make-deathstar.py -- preview.png     # one still image
"""

import math
import os
import subprocess
import sys
import tempfile

import bpy
from mathutils import Vector

argv = sys.argv[sys.argv.index("--") + 1 :] if "--" in sys.argv else []
# the videos go into the plugin folder
here = os.path.join(
    os.path.dirname(os.path.abspath(__file__)), "..", "support", "plugins", "starwars"
)
still = os.path.abspath(argv[0]) if argv and argv[0].endswith(".png") else None
frames = os.path.join(tempfile.gettempdir(), "deathstar-frames")

SIZE = 320  # video size in px (about twice the displayed size)
FRAMES = 1440  # frames of one turn
FPS = 12  # one turn in FRAMES / FPS = 120 s
SAMPLES = 64  # path tracing samples per frame (denoised)
AXIS_TILT = 12  # tilt of the axis to the right (deg)


def encode():
    """encode the frames as seamless loops with alpha channel"""
    pattern = os.path.join(frames, "%04d.png")
    ffmpeg = ["ffmpeg", "-y", "-loglevel", "error", "-framerate", str(FPS)]
    ffmpeg += ["-i", pattern]
    subprocess.run(
        ffmpeg
        + ["-c:v", "libvpx-vp9", "-pix_fmt", "yuva420p", "-crf", "22", "-b:v", "0"]
        + ["-deadline", "good", "-cpu-used", "1", "-auto-alt-ref", "0"]
        + ["-row-mt", "1", os.path.join(here, "deathstar.webm")],
        check=True,
    )
    subprocess.run(
        ffmpeg
        + ["-c:v", "hevc_videotoolbox", "-alpha_quality", "0.9", "-q:v", "75"]
        + ["-tag:v", "hvc1", "-pix_fmt", "bgra", os.path.join(here, "deathstar.mov")],
        check=True,
    )
    print("written: deathstar.webm, deathstar.mov")


if argv and argv[0] == "encode":
    encode()
    sys.exit(0)

bpy.ops.wm.read_factory_settings(use_empty=True)
scene = bpy.context.scene


def active(obj):
    bpy.context.view_layer.objects.active = obj
    for o in bpy.context.view_layer.objects:
        o.select_set(o == obj)


def boolean(obj, cutter, operation="DIFFERENCE"):
    """apply a boolean modifier to obj, then delete the cutter"""
    mod = obj.modifiers.new("boolean", "BOOLEAN")
    mod.operation = operation
    mod.object = cutter
    mod.solver = "EXACT"
    active(obj)
    bpy.ops.object.modifier_apply(modifier=mod.name)
    bpy.data.objects.remove(cutter)


def direction(lat, lon):
    """unit vector to latitude / longitude (deg); the camera looks along +y,
    so lon = 0 faces the camera and negative lon is on its left"""
    lat, lon = math.radians(lat), math.radians(lon)
    return Vector(
        (math.cos(lat) * math.sin(lon), -math.cos(lat) * math.cos(lon), math.sin(lat))
    )


# --- geometry -------------------------------------------------------------

bpy.ops.mesh.primitive_uv_sphere_add(segments=256, ring_count=128, radius=1)
station = bpy.context.active_object
station.name = "station"

# equatorial trench: a thin annulus cut out of the sphere
bpy.ops.mesh.primitive_cylinder_add(vertices=512, radius=1.3, depth=0.045)
trench = bpy.context.active_object
bpy.ops.mesh.primitive_cylinder_add(vertices=512, radius=0.965, depth=0.06)
boolean(trench, bpy.context.active_object)
boolean(station, trench)

# dish: a shallow spherical crater in the northern hemisphere
DISH = direction(30, 32)
DISH_RADIUS = 0.36  # radius of the cutting sphere
DISH_DEPTH = 0.11
bpy.ops.mesh.primitive_uv_sphere_add(
    segments=192,
    ring_count=96,
    radius=DISH_RADIUS,
    location=DISH * (1 + DISH_RADIUS - DISH_DEPTH),
)
boolean(station, bpy.context.active_object)

active(station)
if hasattr(bpy.ops.object, "shade_smooth_by_angle"):
    bpy.ops.object.shade_smooth_by_angle(angle=math.radians(40))
else:
    bpy.ops.object.shade_smooth()

# focus lens in the center of the dish
bpy.ops.mesh.primitive_uv_sphere_add(
    segments=48, ring_count=24, radius=0.03, location=DISH * (1 - DISH_DEPTH)
)
lens = bpy.context.active_object
bpy.ops.object.shade_smooth()

# rotation: station and lens turn around the z axis of "spin", which is
# tilted to the right in the view (around the camera's viewing direction y)
bpy.ops.object.empty_add(location=(0, 0, 0))
axis = bpy.context.active_object
axis.rotation_euler = (0, math.radians(AXIS_TILT), 0)
bpy.ops.object.empty_add(location=(0, 0, 0))
spin = bpy.context.active_object
spin.parent = axis
for obj in (station, lens):
    obj.parent = spin

# --- materials --------------------------------------------------------------


def material(name):
    """new material with an empty node tree; returns it and a node factory"""
    mat = bpy.data.materials.new(name)
    mat.use_nodes = True
    nodes = mat.node_tree.nodes
    nodes.clear()

    def node(kind, **inputs):
        n = nodes.new(kind)
        for key, value in inputs.items():
            n.inputs[key].default_value = value
        return n

    return mat, node, mat.node_tree.links


def metal(name, roughness, metallic=0.35):
    """material with a Principled BSDF; returns it, the BSDF and a factory"""
    mat, node, links = material(name)
    out = node("ShaderNodeOutputMaterial")
    bsdf = node("ShaderNodeBsdfPrincipled", Roughness=roughness, Metallic=metallic)
    links.new(bsdf.outputs["BSDF"], out.inputs["Surface"])
    return mat, bsdf, node, links


def gray(v):
    return (v, v, v * 1.03, 1)


# hull: panels in latitude bands (brick textures on the sphere's UVs, u
# around the equator twice as long as v from pole to pole), a few dark
# detail panels, large-scale brightness variation, seams as relief
hull, bsdf, node, links = metal("hull", 0.55)
uv = node("ShaderNodeTexCoord")
mapping = node("ShaderNodeMapping")
mapping.inputs["Scale"].default_value = (2, 1, 1)
links.new(uv.outputs["UV"], mapping.inputs["Vector"])


def bricks(scale, mortar_size, color1, color2, mortar, bias=0.0):
    b = node(
        "ShaderNodeTexBrick",
        Scale=scale,
        Bias=bias,
        **{
            "Mortar Size": mortar_size,
            "Color1": color1,
            "Color2": color2,
            "Mortar": mortar,
        },
    )
    b.offset = 0.5
    links.new(mapping.outputs["Vector"], b.inputs["Vector"])
    return b


def multiply(a, b):
    m = node("ShaderNodeMix", Factor=1.0)
    m.data_type = "RGBA"
    m.blend_type = "MULTIPLY"
    links.new(a, m.inputs[6])  # A (color)
    links.new(b, m.inputs[7])  # B (color)
    return m.outputs[2]  # Result (color)


coarse = bricks(12, 0.004, gray(0.50), gray(0.62), gray(0.40))
fine = bricks(48, 0.006, gray(0.88), gray(1.0), gray(0.84))
detail = bricks(30, 0.0, gray(0.3), gray(1.0), gray(1.0), bias=0.6)
sectors = node("ShaderNodeTexNoise", Scale=2.5, Detail=2.0)
sector_shade = node("ShaderNodeMapRange", **{"To Min": 0.85, "To Max": 1.12})
links.new(sectors.outputs[0], sector_shade.inputs[0])

base = multiply(coarse.outputs["Color"], fine.outputs["Color"])
base = multiply(base, detail.outputs["Color"])
base = multiply(base, sector_shade.outputs[0])
links.new(base, bsdf.inputs["Base Color"])

# relief (like a normal map): a rounded ridge where the large panels of the
# color texture meet; a brick texture with the same layout as the large
# panels, but wider seams with a smooth profile
ridges = bricks(12, 0.012, gray(0), gray(0), gray(1))
ridges.inputs["Mortar Smooth"].default_value = 1.0
bump = node("ShaderNodeBump", Strength=0.25, Distance=0.002)
links.new(ridges.outputs[1], bump.inputs["Height"])  # mortar mask
links.new(bump.outputs["Normal"], bsdf.inputs["Normal"])

# dish: matte (shows its concave shading), a little noise
dish, dish_bsdf, node, links = metal("dish", 0.75, 0.1)
dish_bsdf.inputs["Base Color"].default_value = gray(0.5)
dish_noise = node("ShaderNodeTexNoise", Scale=120.0, Detail=4.0)
dish_bump = node("ShaderNodeBump", Strength=0.15, Distance=0.002)
links.new(dish_noise.outputs[0], dish_bump.inputs["Height"])
links.new(dish_bump.outputs["Normal"], dish_bsdf.inputs["Normal"])

# trench: dark, with a row of small light windows in the middle of its inner
# wall (cells around the equator, each with a rectangular window; some cells
# dark, the others of random brightness); self-luminous, also on the night
# side
LIGHTS = 120  # cells around the equator
WINDOW = (0.009, 0.005)  # half width, half height of a window (radius 1)
LIGHT_STRENGTH = 2.5
trench_mat, trench_bsdf, node, links = metal("trench", 0.7)
trench_bsdf.inputs["Base Color"].default_value = gray(0.12)
trench_bsdf.inputs["Emission Color"].default_value = (1.0, 0.86, 0.66, 1)


def math_node(operation, a, b=None, c=None):
    """math node; inputs are sockets or numbers"""
    n = node("ShaderNodeMath")
    n.operation = operation
    for i, value in enumerate((a, b, c)):
        if value is None:
            continue
        if isinstance(value, (int, float)):
            n.inputs[i].default_value = value
        else:
            links.new(value, n.inputs[i])
    return n.outputs[0]


coords = node("ShaderNodeTexCoord")
xyz = node("ShaderNodeSeparateXYZ")
links.new(coords.outputs["Object"], xyz.inputs[0])
x, y, z = xyz.outputs
cells = math_node("MULTIPLY", math_node("ARCTAN2", y, x), LIGHTS / (2 * math.pi))
cell = math_node("FLOOR", cells)
spacing = 2 * math.pi * 0.965 / LIGHTS  # cell width on the inner wall
du = math_node("MULTIPLY_ADD", math_node("FRACT", cells), spacing, -0.5 * spacing)


def inside(value, half):
    """1 for |value| < half, soft edge (smoothstep over the outer 30%)"""
    edge = node(
        "ShaderNodeMapRange",
        **{"From Min": 0.7 * half, "From Max": half, "To Min": 1.0, "To Max": 0.0},
    )
    edge.interpolation_type = "SMOOTHSTEP"
    links.new(math_node("ABSOLUTE", value), edge.inputs["Value"])
    return edge.outputs["Result"]


window = math_node("MULTIPLY", inside(du, WINDOW[0]), inside(z, WINDOW[1]))
chance = node("ShaderNodeTexWhiteNoise")
chance.noise_dimensions = "1D"
links.new(cell, chance.inputs["W"])
brightness = math_node(
    "MULTIPLY", chance.outputs["Value"], math_node("GREATER_THAN", chance.outputs["Value"], 0.35)
)
strength = math_node(
    "MULTIPLY", math_node("MULTIPLY", window, brightness), LIGHT_STRENGTH
)
links.new(strength, trench_bsdf.inputs["Emission Strength"])

# lens: dark glass
lens_mat, lens_bsdf, _, _ = metal("lens", 0.3, 0.2)
lens_bsdf.inputs["Base Color"].default_value = gray(0.05)
lens.data.materials.append(lens_mat)

# assign by position (the booleans left empty material slots: replace them):
# faces below the surface are the trench (near the equator) or the dish
station.data.materials.clear()
for m in (hull, dish, trench_mat):
    station.data.materials.append(m)
for poly in station.data.polygons:
    c = poly.center
    if c.length > 0.999:
        poly.material_index = 0
    elif abs(c.z) < 0.03:
        poly.material_index = 2
    elif c.normalized().dot(DISH) > 0.97:
        poly.material_index = 1
    else:
        poly.material_index = 0

# --- light, camera, render --------------------------------------------------

world = bpy.data.worlds.new("space")
world.use_nodes = True
# faint ambient light (starlight), so that the night side is barely visible
# (not rendered: transparent background)
world.node_tree.nodes["Background"].inputs["Color"].default_value = (
    0.02,
    0.022,
    0.027,
    1,
)
scene.world = world

bpy.ops.object.light_add(type="SUN")
sun = bpy.context.active_object
sun.data.energy = 4.0
sun.data.angle = math.radians(0.5)
# the only light: from the upper left, a little from the front (the lower
# right is in shadow)
sun.rotation_euler = Vector((1.0, 0.35, -0.75)).to_track_quat("-Z", "Y").to_euler()

# orthographic camera, slightly above the equatorial plane (8 deg)
bpy.ops.object.camera_add()
camera = bpy.context.active_object
tilt = math.radians(8)
camera.location = (0, -10 * math.cos(tilt), 10 * math.sin(tilt))
camera.rotation_euler = (
    (-camera.location).to_track_quat("-Z", "Y").to_euler()
)
camera.data.type = "ORTHO"
camera.data.ortho_scale = 2.06
scene.camera = camera

scene.render.engine = "CYCLES"

# GPU, if there is one (much faster than the CPU)
cycles = bpy.context.preferences.addons["cycles"].preferences
for backend in ("METAL", "OPTIX", "CUDA", "HIP", "ONEAPI"):
    try:
        cycles.compute_device_type = backend
    except TypeError:  # not available in this build
        continue
    cycles.refresh_devices()
    gpus = [d for d in cycles.devices if d.type != "CPU"]
    if gpus:
        for d in cycles.devices:
            d.use = d.type != "CPU"
        scene.cycles.device = "GPU"
        print("rendering on", backend, [d.name for d in gpus])
        break

scene.cycles.samples = SAMPLES
scene.cycles.use_denoising = True
# global illumination: path tracing; a few bounces suffice for the light
# reflected inside the dish and the trench
scene.cycles.max_bounces = 4
scene.cycles.diffuse_bounces = 2
scene.cycles.glossy_bounces = 2
scene.cycles.transmission_bounces = 0
scene.cycles.volume_bounces = 0
scene.cycles.transparent_max_bounces = 2
scene.render.film_transparent = True
scene.render.resolution_x = scene.render.resolution_y = SIZE
scene.render.resolution_percentage = 100
scene.view_settings.view_transform = "AgX"  # filmic tone mapping
scene.render.image_settings.file_format = "PNG"
scene.render.image_settings.color_mode = "RGBA"

# one turn as animation: frame i at angle 2 pi i / FRAMES (frame FRAMES would
# equal frame 0: seamless loop); keeping the scene data between the frames
# (persistent data) saves rebuilding it for every frame
spin_driver = spin.driver_add("rotation_euler", 2).driver
spin_driver.type = "SCRIPTED"
spin_driver.expression = f"frame * {2 * math.pi / FRAMES!r}"
scene.frame_start = 0
scene.frame_end = FRAMES - 1
scene.render.use_persistent_data = True

if still:
    scene.render.filepath = still
    bpy.ops.render.render(write_still=True)
    print("written:", still)
    sys.exit(0)

os.makedirs(frames, exist_ok=True)
scene.render.filepath = os.path.join(frames, "")  # frames/0000.png ...
bpy.ops.render.render(animation=True)
encode()
