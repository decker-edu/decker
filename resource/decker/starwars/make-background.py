#!/usr/bin/env python3
"""Generate original 'glowing light lines in space' backgrounds (1920x1080).

Near-black space with stars and a faint blue nebula, crossed by glowing blue
light lines (thin bright core, blue glow, wide dark-blue halo). The layout is
mirror-symmetric around the vertical center line: a dominant, gently curved
horizon (always), plus randomly chosen orbit arcs below it, a faint arc across
the sky, bowed vertical ribbons, and loops at the edges and corners. Only the
stars are scattered asymmetrically.

The installed image is ../support/plugins/starwars/background.jpg.

Usage:
  python3 make-background.py ../support/plugins/starwars/background.jpg   # seed 12 (installed)
  python3 make-background.py background.jpg -s 9       # another layout
  python3 make-background.py variant.jpg -n 6          # variant-12.jpg ... variant-17.jpg
  python3 make-background.py variant.jpg -n 6 -s 100   # variant-100.jpg ... variant-105.jpg
"""
import argparse
import math
import os

import numpy as np
from PIL import Image, ImageDraw

W, H = 1920, 1080
SS = 4  # supersampling for anti-aliased lines
HORIZON_Y = 0.715 * H

# colors (linear-ish RGB in 0..1), sampled from the reference look
CORE = np.array([0.55, 0.78, 0.90])
GLOW = np.array([0.19, 0.43, 0.57])
HALO = np.array([0.05, 0.23, 0.36])
SKY_TOP = np.array([0.010, 0.025, 0.040])
SKY_BOTTOM = np.array([0.015, 0.040, 0.060])


# ------------------------------------------------------------------ helpers
def blur(img, sigma):
    """Gaussian blur of a 2D float array via FFT (zero-padded)."""
    pad = int(3 * sigma) + 2
    a = np.pad(img, pad, mode="constant")
    h, w = a.shape
    fy = np.fft.fftfreq(h)[:, None]
    fx = np.fft.rfftfreq(w)[None, :]
    g = np.exp(-2 * (math.pi * sigma) ** 2 * (fx**2 + fy**2))
    out = np.fft.irfft2(np.fft.rfft2(a) * g, s=a.shape)
    return out[pad:-pad, pad:-pad]


def ellipse_points(cx, cy, rx, ry, tilt_deg=0.0, t0=0.0, t1=360.0, n=2000):
    t = np.radians(np.linspace(t0, t1, n))
    c, s = math.cos(math.radians(tilt_deg)), math.sin(math.radians(tilt_deg))
    x, y = rx * np.cos(t), ry * np.sin(t)
    return list(zip(cx + c * x - s * y, cy + s * x + c * y))


def mirror(pts):
    """Mirror points at the vertical center line."""
    return [(W - x, y) for x, y in pts]


class LineLayer:
    """Grayscale intensity layer for the light lines, drawn supersampled."""

    def __init__(self):
        self.img = Image.new("L", (W * SS, H * SS), 0)
        self.draw = ImageDraw.Draw(self.img)

    def line(self, pts, intensity=1.0, width=2.0):
        v = int(round(255 * max(0.0, min(1.0, intensity))))
        p = [(x * SS, y * SS) for x, y in pts]
        self.draw.line(p, fill=v, width=max(1, int(round(width * SS))), joint="curve")

    def ribbon(self, edge_a, edge_b, intensity, width=1.4):
        """Two parallel edges with a faint translucent band in between."""
        poly = edge_a + edge_b[::-1]
        v = int(round(255 * intensity * 0.12))
        self.draw.polygon([(x * SS, y * SS) for x, y in poly], fill=v)
        self.line(edge_a, intensity, width)
        self.line(edge_b, intensity * 0.8, width)

    # symmetric versions: the shape and its mirror image
    def line2(self, pts, intensity=1.0, width=2.0):
        self.line(pts, intensity, width)
        self.line(mirror(pts), intensity, width)

    def ribbon2(self, edge_a, edge_b, intensity, width=1.4):
        self.ribbon(edge_a, edge_b, intensity, width)
        self.ribbon(mirror(edge_a), mirror(edge_b), intensity, width)

    def array(self):
        a = np.asarray(self.img, dtype=np.float32) / 255.0
        return a.reshape(H, SS, W, SS).mean(axis=(1, 3))


# ------------------------------------------------------------------ layout
def draw_lines(rng):
    """Random, mirror-symmetric line layout; returns (line layer, horizon R)."""
    L = LineLayer()
    u = rng.uniform

    # dominant horizon: a huge, very flat arc across the whole image
    R = u(11000, 17000)
    L.line(ellipse_points(W / 2, HORIZON_Y + R, R, R, 0, 262, 278, 4000), 1.0, 2.2)

    # 1-3 orbit arcs below the horizon (upper halves of wide, flat ellipses),
    # the first one brightest
    for k in range(rng.integers(1, 4)):
        top = HORIZON_Y + u(60, 120) + k * u(50, 90)  # highest point of the arc
        rx = u(1000, 1900)
        ry = u(300, 560)
        L.line(ellipse_points(W / 2, top + ry, rx, ry, 0, 180, 360), [0.85, 0.5, 0.3][k], 2.0 - 0.3 * k)

    # faint, wide arc across the upper sky (sometimes)
    if u() < 0.7:
        ry = u(950, 1250)
        top = u(30, 160)
        L.line(ellipse_points(W / 2, top + ry, u(1300, 2000), ry, 0, 180, 360), 0.28, 1.5)

    # 0-2 mirrored pairs of tall, gently bowed vertical ribbons
    for k in range(rng.integers(0, 3)):
        x = W / 2 - u(220, 780)  # left ribbon; the right one is its mirror
        bow = u(80, 220) * rng.choice([-1, 1])  # bulge to the outside or inside
        cy, ry, tilt = u(300, 650), u(950, 1200), u(-4, 4)
        gap = u(7, 12)
        if bow > 0:  # right half of an ellipse: bulges to the right
            edge = lambda o: ellipse_points(x - bow + o, cy, bow, ry, tilt, -90, 90)
        else:  # left half: bulges to the left
            edge = lambda o: ellipse_points(x - bow + o, cy, -bow, ry, tilt, 90, 270)
        L.ribbon2(edge(-gap / 2), edge(gap / 2), [0.16, 0.11][k], 1.2)

    # loops at the left / right edges, partly outside the image (sometimes)
    if u() < 0.6:
        cx, cy = u(40, 160), u(380, 680)
        rx, ry, tilt = u(100, 170), u(280, 420), u(10, 30)
        gap = u(10, 16)
        a = ellipse_points(cx, cy, rx - gap / 2, ry, tilt)
        b = ellipse_points(cx, cy, rx + gap / 2, ry, tilt)
        L.ribbon2(a, b, u(0.28, 0.4), 1.4)

    # flat loops in the lower corners (sometimes)
    if u() < 0.5:
        cx, cy = u(80, 260), u(950, 1020)
        rx, ry, tilt = u(160, 260), u(50, 95), u(-10, 0)
        gap = u(7, 11)
        a = ellipse_points(cx, cy, rx - gap / 2, ry, tilt)
        b = ellipse_points(cx, cy, rx + gap / 2, ry, tilt)
        L.ribbon2(a, b, u(0.22, 0.32), 1.3)

    return L, R


# ------------------------------------------------------------------ render
def render(seed):
    rng = np.random.default_rng(seed)

    # sky gradient
    yy = np.linspace(0, 1, H)[:, None, None]
    img = SKY_TOP * (1 - yy) + SKY_BOTTOM * yy
    img = np.broadcast_to(img, (H, W, 3)).copy()

    # nebula: smooth low-frequency noise in a broad band above the horizon,
    # pushed to the left and right edges (the center is hidden by the person
    # in front of the webcam)
    noise = blur(rng.standard_normal((H, W)), 140) + 0.35 * blur(rng.standard_normal((H, W)), 45)
    noise = (noise - noise.min()) / (noise.max() - noise.min())
    noise = noise**2.2
    band = np.exp(-(((np.arange(H) - 0.55 * H) / (0.24 * H)) ** 2))[:, None]
    side = 0.12 + 0.88 * (1 - np.exp(-(((np.arange(W) - 0.5 * W) / (0.27 * W)) ** 2)))[None, :]
    neb = noise * band * side
    neb = neb / (neb.max() + 1e-6)
    img += neb[..., None] * np.array([0.05, 0.16, 0.24]) * 1.1
    dust = np.clip(blur(rng.standard_normal((H, W)), 1.2) * 3 - 1.2, 0, None) * neb
    img += dust[..., None] * np.array([0.25, 0.45, 0.6]) * 0.25

    # stars: many faint ones, a few bright ones with a small glow, one cluster
    stars = np.zeros((H, W), np.float32)
    n = 4200
    xs, ys = rng.integers(0, W, n), rng.integers(0, H, n)
    mag = rng.pareto(2.6, n) * 0.18 + 0.06
    stars[ys, xs] += np.clip(mag, 0, 1.6)
    m = 700
    ccx, ccy = rng.uniform(200, W - 200), rng.uniform(120, 320)
    cx, cy = rng.normal(ccx, 120, m), rng.normal(ccy, 80, m)
    ok = (cx >= 0) & (cx < W) & (cy >= 0) & (cy < H)
    stars[cy[ok].astype(int), cx[ok].astype(int)] += rng.uniform(0.05, 0.35, ok.sum())
    star_img = blur(stars, 0.55) * 2.2
    bright = np.where(stars > 0.9, stars, 0)
    star_glow = blur(bright, 3.0) * 6
    img += (star_img + star_glow)[..., None] * np.array([0.85, 0.93, 1.0])

    # light lines: core, glow, halo
    L, R = draw_lines(rng)
    lines = L.array()
    mod = 0.8 + 0.4 * np.clip(blur(rng.standard_normal((H, W)), 2.0) * 4 + 0.5, 0, 1)
    lines = lines * mod
    img += blur(lines, 0.7)[..., None] * CORE * 2.4
    img += blur(lines, 4.5)[..., None] * GLOW * 5.0
    img += blur(lines, 22)[..., None] * HALO * 11.0

    # glittering dust along the horizon
    k = 2500
    dx = rng.uniform(0, W, k)
    dy = HORIZON_Y + (dx - W / 2) ** 2 / (2 * R) + rng.normal(0, 2.5, k)
    okk = (dy >= 0) & (dy < H)
    sp = np.zeros((H, W), np.float32)
    sp[dy[okk].astype(int), dx[okk].astype(int)] += rng.uniform(0.2, 0.9, okk.sum())
    img += blur(sp, 0.6)[..., None] * CORE * 1.2

    # soft tone mapping, slight vignette
    vx = (np.arange(W) - W / 2) / (W / 2)
    vy = (np.arange(H) - H / 2) / (H / 2)
    vig = 1 - 0.35 * np.clip(vx[None, :] ** 2 * 0.6 + vy[:, None] ** 2 * 0.8, 0, 1)
    img *= vig[..., None]
    img = 1 - np.exp(-img * 1.15)
    img = np.clip(img, 0, 1) ** (1 / 1.1)
    return Image.fromarray((img * 255 + 0.5).astype(np.uint8))


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("output", help="output image, e.g. background.jpg")
    ap.add_argument("-s", "--seed", type=int, default=12, help="random seed (default: 12)")
    ap.add_argument("-n", "--variants", type=int, default=1,
                    help="number of variants; with n > 1, writes <name>-<seed>.<ext> for n consecutive seeds")
    args = ap.parse_args()

    base, ext = os.path.splitext(args.output)
    for seed in range(args.seed, args.seed + args.variants):
        out = args.output if args.variants == 1 else f"{base}-{seed}{ext or '.jpg'}"
        render(seed).save(out, quality=90)
        print("wrote", out)


if __name__ == "__main__":
    main()
