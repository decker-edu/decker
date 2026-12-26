"""Blender worker for make-astrobunny.py; run through the launcher."""
import json
import math
import os
import sys
import time

import bpy
import numpy as np
from mathutils import Matrix, Vector

# --- geometry (units of the original mesh: about 0.15 long) -----------------
C = np.array([-0.0741, 0.1372, 0.0215])  # helmet center
R = 0.0415                             # helmet radius: the head without ears
# viewing direction of the helmet: the visor is in front of the rim plane
UP = np.array([-0.65, -0.12, 0.73]); UP /= np.linalg.norm(UP)
D = 0.004                              # visor rim lies D behind the center
FUR, SUIT, SHELL, RIM, PACK, DARK, LAMP = range(7)
LAMP_POS, LAMP_RADIUS = np.array([0.028, 0.182, -0.016]), 0.0038  # antenna tip
LAMP_COLOR = (1.0, 0.03, 0.01)  # emission; saturated, since AgX whitens bright reds


def load(path):
    V, F = [], []
    with open(path, errors="replace") as f:
        for line in f:
            p = line.split()
            if p and p[0] == "v": V.append([float(x) for x in p[1:4]])
            elif p and p[0] == "f": F.append([int(x.split("/")[0]) - 1 for x in p[1:4]])
    return np.array(V), np.array(F)


def grid(fn, nu, nv):
    """mesh of a closed parametric surface fn(u, v), u, v in [0, 1]"""
    u, v = np.meshgrid(np.linspace(0, 1, nu + 1), np.linspace(0, 1, nv + 1), indexing="ij")
    P = fn(u.ravel(), v.ravel())
    i, j = np.meshgrid(np.arange(nu), np.arange(nv), indexing="ij")
    a = (i * (nv + 1) + j).ravel(); b = a + nv + 1
    return P, np.concatenate([np.stack([a, b, b + 1], 1), np.stack([a, b + 1, a + 1], 1)])


E1 = np.cross(UP, [0, 0, 1.0]); E1 /= np.linalg.norm(E1)
E2 = np.cross(UP, E1)


def ring(height, major, minor, squash=1.0):
    def fn(u, v):
        a, b = 2 * np.pi * u, 2 * np.pi * v
        r = major + minor * np.cos(b)
        return (C + UP * height + np.outer(r * np.cos(a), E1) + np.outer(r * np.sin(a), E2)
                + np.outer(squash * minor * np.sin(b), UP))
    return grid(fn, 160, 20)


def shell():
    """opaque back of the helmet, behind the visor rim; the ears pass through it"""
    top = math.acos(-D / R)
    def fn(u, v):
        a, t = 2 * np.pi * u, top + (math.pi - top) * v
        return C + R * (np.outer(np.sin(t) * np.cos(a), E1) + np.outer(np.sin(t) * np.sin(a), E2)
                        + np.outer(np.cos(t), UP))
    return grid(fn, 160, 40)


def box(center, half, angle, power=0.3):
    """rounded box (superellipsoid), turned by angle around z"""
    def fn(u, v):
        a, t = 2 * np.pi * u, np.pi * (v - 0.5)
        s = lambda x: np.sign(x) * np.abs(x) ** power
        p = np.stack([s(np.cos(t)) * s(np.cos(a)), s(np.sin(t)), s(np.cos(t)) * s(np.sin(a))], 1) * half
        c, d = math.cos(angle), math.sin(angle)
        return p @ np.array([[c, d, 0], [-d, c, 0], [0, 0, 1]]) + center
    return grid(fn, 96, 64)


def tube(points, radius):
    """tube along a smooth curve through the points"""
    P = np.array(points, float); n = len(P)
    t = np.linspace(0, n - 1, 60)
    q = np.empty((60, 3))
    for k, s in enumerate(t):  # Catmull-Rom spline
        i = min(int(s), n - 2); f = s - i
        p0, p1, p2, p3 = P[max(i - 1, 0)], P[i], P[i + 1], P[min(i + 2, n - 1)]
        q[k] = 0.5 * (2 * p1 + (p2 - p0) * f + (2 * p0 - 5 * p1 + 4 * p2 - p3) * f**2 + (3 * p1 - p0 - 3 * p2 + p3) * f**3)
    T = np.gradient(q, axis=0); T /= np.linalg.norm(T, axis=1)[:, None]
    A = np.cross(T, [0.3, 0.2, 0.93]); A /= np.linalg.norm(A, axis=1)[:, None]
    B = np.cross(T, A)
    def fn(u, v):
        k = np.rint(u * 59).astype(int); a = 2 * np.pi * v
        return q[k] + radius * (np.cos(a)[:, None] * A[k] + np.sin(a)[:, None] * B[k])
    return grid(fn, 59, 12)


def collar(V, F, radius=0.0030, harmonics=7):
    """closed tube along the curve where the helmet sphere meets the body"""
    h = np.linalg.norm(V - C, axis=1) - R
    nxt, pos = {}, {}
    for f in F[(np.ptp(np.sign(h[F]), axis=1) > 0) & (V[F][:, :, 1].max(1) < 0.143)]:
        ends = []
        for i, j in ((f[0], f[1]), (f[1], f[2]), (f[2], f[0])):
            if (h[i] > 0) != (h[j] > 0):
                key = (min(i, j), max(i, j)); w = h[i] / (h[i] - h[j])
                pos[key] = V[i] * (1 - w) + V[j] * w; ends.append(key)
        a, b = ends
        nxt.setdefault(a, []).append(b); nxt.setdefault(b, []).append(a)
    loops, seen = [], set()
    for start in nxt:
        if start in seen: continue
        loop, k = [], start
        while k is not None:
            seen.add(k); loop.append(pos[k])
            k = next((m for m in nxt[k] if m not in seen), None)
        loops.append(np.array(loop))
    P = max(loops, key=len)
    # resample by arc length, smooth (low frequencies only), back onto the sphere
    P = np.concatenate([P, P[:1]]); L = np.r_[0, np.cumsum(np.linalg.norm(np.diff(P, axis=0), axis=1))]
    n = 240; q = np.stack([np.interp(np.arange(n) / n * L[-1], L, P[:, k]) for k in range(3)], 1)
    Q = np.fft.rfft(q, axis=0); Q[harmonics + 1:] = 0; q = np.fft.irfft(Q, n, axis=0)
    A = q - C; A /= np.linalg.norm(A, axis=1)[:, None]; q = C + A * R
    T = np.roll(q, -1, 0) - np.roll(q, 1, 0); B = np.cross(T, A); B /= np.linalg.norm(B, axis=1)[:, None]
    def fn(u, v):
        k = np.rint(u * n).astype(int) % n; a = 2 * np.pi * v
        return q[k] + radius * (np.cos(a)[:, None] * A[k] + np.sin(a)[:, None] * B[k])
    return grid(fn, n, 20)


def build(path):
    V, F = load(path)
    # suit fabric over the ears: a bit thicker than the ears themselves
    N = np.zeros_like(V); fn = np.cross(V[F[:, 1]] - V[F[:, 0]], V[F[:, 2]] - V[F[:, 0]])
    for i in range(3): np.add.at(N, F[:, i], fn)
    N /= np.linalg.norm(N, axis=1)[:, None] + 1e-30
    w = np.clip((np.linalg.norm(V - C, axis=1) - R + 0.004) / 0.004, 0, 1) * (V[:, 1] > 0.143)
    V = V + N * (0.0016 * w)[:, None]
    parts = [(V, F, SUIT)]
    parts.append((*collar(V, F), RIM))
    parts.append((*shell(), SHELL))
    parts.append((*ring(-D, math.sqrt(R * R - D * D) + 0.0008, 0.0030, 1.0), RIM))
    parts.append((*box(np.array([0.006, 0.1395, 0.004]), np.array([0.021, 0.0115, 0.028]), -0.12), PACK))
    ant = [[0.018, 0.146, -0.014], [0.022, 0.164, -0.015], LAMP_POS]
    parts.append((*tube(ant, 0.0011), DARK))
    parts.append((*box(LAMP_POS, np.full(3, LAMP_RADIUS), 0, 1.0), LAMP))
    parts.append((*tube([[0.006, 0.138, 0.026], [0.004, 0.133, 0.043], [-0.014, 0.125, 0.047], [-0.035, 0.123, 0.036]], 0.0034), DARK))
    Vs, Ns, Fs, Ms, o = [], [], [], [], 0
    for v, f, m in parts:
        a, b, c = v[f[:, 0]], v[f[:, 1]], v[f[:, 2]]
        fn = np.cross(b - a, c - a); n = np.zeros_like(v)
        for i in range(3): np.add.at(n, f[:, i], fn)
        n /= np.linalg.norm(n, axis=1)[:, None] + 1e-30
        Vs.append(v); Ns.append(n); Fs.append(f + o); Ms.append(np.full(len(f), m)); o += len(v)
    return np.concatenate(Vs), np.concatenate(Ns), np.concatenate(Fs), np.concatenate(Ms)


def configure_gpu(scene):
    """Select a real Cycles GPU and disable CPU rendering; never silently fall back."""
    prefs = bpy.context.preferences.addons['cycles'].preferences
    backends = ('METAL',) if sys.platform == 'darwin' else ('OPTIX', 'CUDA', 'HIP', 'ONEAPI')
    for backend in backends:
        try:
            prefs.compute_device_type = backend
            prefs.get_devices()
        except (TypeError, RuntimeError):
            continue
        devices = [d for d in prefs.devices if d.type == backend]
        if not devices:
            continue
        for device in prefs.devices:
            device.use = device.type == backend
        scene.render.engine = 'CYCLES'
        scene.cycles.device = 'GPU'
        print(f"Cycles GPU: {backend} — {', '.join(d.name for d in devices)}", flush=True)
        return
    raise RuntimeError(
        'No Cycles GPU available. On macOS, Blender needs Metal GPU access. '
        'Run outside a restricted sandbox and check Cycles Render Devices in Blender.'
    )


def material(name, color, roughness=0.5, metallic=0.0):
    mat = bpy.data.materials.new(name)
    mat.use_nodes = True
    bsdf = mat.node_tree.nodes.get('Principled BSDF')
    bsdf.inputs['Base Color'].default_value = (*color, 1)
    bsdf.inputs['Roughness'].default_value = roughness
    bsdf.inputs['Metallic'].default_value = metallic
    return mat, bsdf


FUR_COLOR = (0.55, 0.33, 0.18)   # linear RGB of the face fur
FUR_ROUGHNESS = 0.8


def suit_shader(mat, bsdf):
    """Fur, cuffs, stripes, boots and tail as a procedural texture.

    The scan has no UV coordinates, so instead of an image the pattern is a
    function of the object-space position, evaluated for every shading sample:
    edges stay sharp at any resolution instead of following the triangles.
    """
    nodes, links = mat.node_tree.nodes, mat.node_tree.links

    def node(kind, *inputs, **props):
        n = nodes.new(kind)
        for key, value in props.items():
            setattr(n, key, value)
        for i, x in enumerate(inputs):
            if isinstance(x, bpy.types.NodeSocket):
                links.new(x, n.inputs[i])
            elif x is not None:
                n.inputs[i].default_value = x
        return n

    def op(operation, a, b=0.0):
        return node('ShaderNodeMath', a, b, operation=operation).outputs[0]

    def smooth(lo, hi, x):  # smoothstep from 0 at lo to 1 at hi
        return node('ShaderNodeMapRange', x, lo, hi, 0.0, 1.0,
                    interpolation_type='SMOOTHSTEP').outputs[0]

    def socket(sockets, identifier):
        return next(s for s in sockets if s.identifier == identifier)

    def mix(fac, a, b, kind='RGBA'):
        n = node('ShaderNodeMix', data_type=kind)
        suffix = 'Color' if kind == 'RGBA' else 'Float'
        links.new(fac, n.inputs['Factor'])
        for name, value in (('A', a), ('B', b)):
            target = socket(n.inputs, f'{name}_{suffix}')
            if isinstance(value, bpy.types.NodeSocket):
                links.new(value, target)
            else:
                target.default_value = (*value, 1) if kind == 'RGBA' else value
        return socket(n.outputs, f'Result_{suffix}')

    position = node('ShaderNodeTexCoord').outputs['Object']  # object = world here
    xyz = node('ShaderNodeSeparateXYZ', position)
    x, y = xyz.outputs['X'], xyz.outputs['Y']
    distance = node('ShaderNodeVectorMath', position, tuple(C), operation='DISTANCE').outputs['Value']
    e = 0.0003  # half width of the anti-aliased boundaries

    color = (0.62, 0.63, 0.66)
    orange = (0.80, 0.17, 0.02)
    # two stripes across the back: bands of constant 0.94 x - 0.34 (y - 0.08)
    s = op('SUBTRACT', op('MULTIPLY', x, 0.94), op('MULTIPLY', op('SUBTRACT', y, 0.08), 0.34))
    for s0 in (0.020, 0.029):
        color = mix(smooth(0.0026, 0.0020, op('ABSOLUTE', op('SUBTRACT', s, s0))), color, orange)
    color = mix(smooth(0.0495, 0.0485, y), color, (0.16, 0.18, 0.22))  # boots
    tail = op('MULTIPLY', smooth(-e, e, op('SUBTRACT', op('SUBTRACT', x, 0.026),
                                            op('MULTIPLY', op('SUBTRACT', y, 0.038), 0.55))),
              smooth(0.078 + e, 0.078 - e, y))
    color = mix(tail, color, (0.88, 0.88, 0.88))
    cuffs = op('MULTIPLY', smooth(0.143 - e, 0.143 + e, y),
               smooth(R + 0.0045 + e, R + 0.0045 - e, distance))
    color = mix(cuffs, color, orange)
    # fur inside the helmet, mottled by noise
    fur = smooth(R + e, R - e, distance)
    noise = node('ShaderNodeTexNoise', position, None, 250.0).outputs['Fac']
    variation = smooth(0.3, 0.7, noise)
    fur_color = mix(variation, tuple(0.85 * c for c in FUR_COLOR), tuple(1.15 * c for c in FUR_COLOR))
    color = mix(fur, color, fur_color)
    links.new(color, bsdf.inputs['Base Color'])
    links.new(mix(fur, bsdf.inputs['Roughness'].default_value, FUR_ROUGHNESS, 'FLOAT'),
              bsdf.inputs['Roughness'])


def mesh_object(name, V, F):
    mesh = bpy.data.meshes.new(name)
    mesh.from_pydata(V.tolist(), [], F.tolist())
    mesh.update()
    mesh.polygons.foreach_set('use_smooth', np.ones(len(F), dtype=bool))
    obj = bpy.data.objects.new(name, mesh)
    bpy.context.collection.objects.link(obj)
    return obj


def astronaut(mesh_path):
    V, N, F, mat_ids = build(mesh_path)
    bunny = mesh_object('Astronaut bunny', V, F)
    mesh = bunny.data
    mesh.normals_split_custom_set_from_vertices(N.tolist())
    definitions = [
        ('Fur', FUR_COLOR, FUR_ROUGHNESS, 0),
        ('Suit', (0.62, 0.63, 0.66), 0.65, 0),
        ('Helmet shell', (0.62, 0.63, 0.66), 0.3, 0),
        ('Orange rims', (0.80, 0.19, 0.03), 0.3, 0.15),
        ('Backpack', (0.36, 0.40, 0.47), 0.4, 0.15),
        ('Hose and antenna', (0.10, 0.11, 0.13), 0.4, 0),
        ('Blinking lamp', (0.30, 0.02, 0.015), 0.25, 0),
    ]
    lamp = None
    for i, (name, color, roughness, metallic) in enumerate(definitions):
        mat, bsdf = material(name, color, roughness, metallic)
        mesh.materials.append(mat)
        if i == SUIT:
            suit_shader(mat, bsdf)
        if i == LAMP:
            bsdf.inputs['Emission Color'].default_value = (*LAMP_COLOR, 1)
            lamp = bsdf.inputs['Emission Strength']
    mesh.polygons.foreach_set('material_index', mat_ids.astype(np.int32))

    # Thin, non-refracting visor, as in the original renderer. Fresnel controls
    # reflective coverage so the transparent PNG also works on dark slides.
    top = math.acos(-D / R)
    def visor_surface(u, v):
        a, t = 2 * np.pi * u, top * v
        return C + R * (np.outer(np.sin(t) * np.cos(a), E1)
                        + np.outer(np.sin(t) * np.sin(a), E2)
                        + np.outer(np.cos(t), UP))
    # grid() winds these faces inward; the Fresnel node needs outward normals,
    # otherwise it treats every hit as leaving the glass and shows total
    # internal reflection over the outer part of the visor.
    P, Fv = grid(visor_surface, 160, 80)
    visor = mesh_object('Transparent visor', P, Fv[:, ::-1])
    mat = bpy.data.materials.new('Visor glass')
    mat.use_nodes = True
    nodes, links = mat.node_tree.nodes, mat.node_tree.links
    nodes.clear()
    output = nodes.new('ShaderNodeOutputMaterial')
    transparent = nodes.new('ShaderNodeBsdfTransparent')
    transparent.inputs['Color'].default_value = (0.96, 0.98, 1.0, 1.0)
    reflection = nodes.new('ShaderNodeBsdfPrincipled')
    reflection.inputs['Base Color'].default_value = (0.85, 0.93, 1.0, 1)
    reflection.inputs['Metallic'].default_value = 1
    reflection.inputs['Roughness'].default_value = 0.06
    fresnel = nodes.new('ShaderNodeFresnel')
    fresnel.inputs['IOR'].default_value = 1.45
    mix = nodes.new('ShaderNodeMixShader')
    links.new(fresnel.outputs['Fac'], mix.inputs[0])
    links.new(transparent.outputs[0], mix.inputs[1])
    links.new(reflection.outputs[0], mix.inputs[2])
    links.new(mix.outputs[0], output.inputs['Surface'])
    visor.data.materials.append(mat)
    # Thin glass passes nearly all light, but Cycles treats the reflective part
    # of the mix as opaque for shadow rays: at grazing light that shadows the face.
    visor.visible_shadow = False
    return lamp


def light(name, kind, color, energy, size=0.1):
    data = bpy.data.lights.new(name, kind)
    data.color = color
    data.energy = energy
    if kind == 'AREA':
        data.shape = 'DISK'
        data.size = size
    obj = bpy.data.objects.new(name, data)
    bpy.context.collection.objects.link(obj)
    return obj


def aim(obj, location, target):
    obj.location = location
    obj.rotation_euler = (Vector(target) - obj.location).to_track_quat('-Z', 'Y').to_euler()


def rot(axis, a):
    c, s = math.cos(a), math.sin(a)
    return np.array({
        'x': [[1, 0, 0], [0, c, -s], [0, s, c]],
        'y': [[c, 0, s], [0, 1, 0], [-s, 0, c]],
        'z': [[c, -s, 0], [s, c, 0], [0, 0, 1]],
    }[axis])


def setup(config):
    scene = bpy.context.scene
    configure_gpu(scene)
    bpy.ops.object.select_all(action='SELECT')
    bpy.ops.object.delete(use_global=False)
    scene.render.resolution_x = scene.render.resolution_y = config['size']
    scene.render.resolution_percentage = 100
    scene.render.fps = config['fps']
    scene.render.film_transparent = True
    scene.render.image_settings.file_format = 'PNG'
    scene.render.image_settings.color_mode = 'RGBA'
    scene.render.image_settings.color_depth = '8'
    scene.render.use_file_extension = True
    scene.render.use_persistent_data = True
    scene.cycles.samples = config['samples']
    scene.cycles.use_denoising = True
    # Keep the denoiser on the GPU too, where supported by the installed version.
    if hasattr(scene.cycles, 'denoising_use_gpu'):
        scene.cycles.denoising_use_gpu = True
    scene.cycles.transparent_max_bounces = 16
    scene.cycles.max_bounces = 8
    scene.view_settings.view_transform = 'AgX'
    scene.world.use_nodes = True
    background = scene.world.node_tree.nodes.get('Background')
    background.inputs['Color'].default_value = (0.13, 0.17, 0.24, 1)
    background.inputs['Strength'].default_value = 0.6
    lamp = astronaut(config['mesh'])
    camera_data = bpy.data.cameras.new('Orthographic camera')
    camera_data.type = 'ORTHO'
    camera_data.ortho_scale = 0.236
    camera_data.clip_start = 0.001
    camera_data.clip_end = 10
    camera = bpy.data.objects.new('Camera', camera_data)
    bpy.context.collection.objects.link(camera)
    scene.camera = camera
    sun = light('Sun', 'SUN', (1.0, 0.948, 0.874), 1.35)
    sun.data.angle = 0.04
    fill = light('Blue fill', 'AREA', (0.35, 0.65, 1.0), 0.12, 0.18)
    panel = light('Visor softbox', 'AREA', (1.0, 0.97, 0.9), 1.0, 0.12)
    return scene, camera, sun, fill, panel, lamp


# Key light (sun and visor softbox), relative to the camera: x right, y up,
# z towards the viewer.
SUN_DIR = (-0.92, 0.35, 0.30)
# Antenna lamp: emission strength when lit and unlit; lit for BLINK_ON
# seconds at the start of every BLINK_PERIOD seconds.
LAMP_ON, LAMP_OFF = 1.0, 0.0
BLINK_PERIOD, BLINK_ON = 2.0, 0.35


def render_frame(objects, config, turn, output, seed=1):
    scene, camera, sun, fill, panel, lamp = objects
    a = 2 * math.pi * turn
    W = rot('z', 0.22 + 0.16 * math.sin(a)) @ rot('x', 0.30 + 0.16 * math.cos(a)) @ rot('y', a + 0.75)
    center = np.array([-0.017, 0.118, -0.002])
    camera.matrix_world = Matrix(W.T.tolist()).to_4x4()
    camera.location = center + W[2] * 0.5
    unit = lambda v: np.array(v) / np.linalg.norm(v)
    sun_dir = unit(SUN_DIR) @ W
    fill_dir = unit([0.8, -0.35, 0.1]) @ W
    aim(sun, center + sun_dir, center)
    aim(fill, center + fill_dir * 0.25, center)
    aim(panel, center + sun_dir * 0.30, C)
    seconds = turn * config['frames'] / config['fps']
    lamp.default_value = LAMP_ON if seconds % BLINK_PERIOD < BLINK_ON else LAMP_OFF
    scene.cycles.seed = seed
    scene.render.filepath = output
    bpy.ops.render.render(write_still=True)


def main():
    config = json.loads(sys.argv[sys.argv.index('--') + 1])
    start = time.time()
    objects = setup(config)
    if config['output']:
        render_frame(objects, config, config['turn'], config['output'])
        print(f"written: {config['output']} ({time.time() - start:.1f} s)", flush=True)
        return
    frames_dir = config['frames_dir']
    os.makedirs(frames_dir, exist_ok=True)
    # Match the original re-render behavior, after GPU and scene setup succeed.
    for name in os.listdir(frames_dir):
        if name.endswith('.png'):
            os.remove(os.path.join(frames_dir, name))
    for i in range(config['frames']):
        render_frame(objects, config, i / config['frames'],
                     os.path.join(frames_dir, f'{i:04d}.png'), i + 1)
        if i % 12 == 11:
            print(f"frame {i + 1} / {config['frames']} ({time.time() - start:.0f} s)", flush=True)


if __name__ == '__main__':
    main()
