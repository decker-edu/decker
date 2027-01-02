"""
Render the astronaut bunny with the local Blender installation, using Cycles
on the GPU (Metal on macOS). Transparent frames are encoded by ffmpeg as:

  astrobunny.webm   VP9 (Chrome, Firefox)
  astrobunny.mov    HEVC with alpha (Safari; macOS VideoToolbox)

written to the plugin folder ../support/plugins/starwars.

Usage (Python 3, Blender 4.2+, ffmpeg; no pip packages needed):

    python3 make-astrobunny.py                      # render, encode
    python3 make-astrobunny.py encode               # encode existing frames
    python3 make-astrobunny.py preview.png [turn]   # still image, turn 0..1

Set BLENDER_BIN to override the Blender executable. Blender is otherwise
found on PATH or in /Applications/Blender.app. Ray tracing and shading use
the GPU; mesh preparation, PNG output and WebM encoding use the CPU.
Rendering fails with a clear error if no supported GPU is available.

Needs stanford-bunny.obj next to this script (original scale/orientation).
Source: Stanford 3D Scanning Repository,
https://graphics.stanford.edu/data/3Dscanrep/

Frames remain in astrobunny-frames in the temporary folder for re-encoding.
"""
import json
import math
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

here = Path(__file__).resolve().parent
plugin = here.parent / "support" / "plugins" / "starwars"  # the videos go here
MESH = here / "stanford-bunny.obj"
frames = Path(tempfile.gettempdir()) / "astrobunny-frames"

SIZE = 320
FRAMES = 288
FPS = 12  # 24-second turn; lamp blinks every 2 seconds
SAMPLES = 64
STILL_SIZE, STILL_SAMPLES = 640, 96


def encode():
    """Encode the existing transparent PNG frames, without launching Blender."""
    ffmpeg = ["ffmpeg", "-y", "-loglevel", "error", "-framerate", str(FPS)]
    ffmpeg += ["-i", str(frames / "%04d.png")]
    subprocess.run(
        ffmpeg
        + ["-c:v", "libvpx-vp9", "-pix_fmt", "yuva420p", "-crf", "22", "-b:v", "0"]
        + ["-deadline", "good", "-cpu-used", "1", "-auto-alt-ref", "0"]
        + ["-row-mt", "1", str(plugin / "astrobunny.webm")],
        check=True,
    )
    print("written: astrobunny.webm", flush=True)
    if sys.platform != "darwin":
        print("skipped: astrobunny.mov (needs macOS)")
        return
    subprocess.run(
        ffmpeg
        + ["-c:v", "hevc_videotoolbox", "-alpha_quality", "0.9", "-q:v", "75"]
        + ["-tag:v", "hvc1", "-pix_fmt", "bgra", str(plugin / "astrobunny.mov")],
        check=True,
    )
    print("written: astrobunny.mov", flush=True)


def blender_executable():
    # Resolve symlinks: Blender locates its bundled Python relative to the
    # path it was started from, so a link such as ~/bin/blender breaks it.
    override = os.environ.get("BLENDER_BIN")
    if override:
        executable = shutil.which(override)
        if executable:
            return os.path.realpath(executable)
        sys.exit(f"BLENDER_BIN is not an executable: {override}")
    executable = shutil.which("blender")
    if executable:
        return os.path.realpath(executable)
    mac_app = "/Applications/Blender.app/Contents/MacOS/Blender"
    if os.access(mac_app, os.X_OK):
        return mac_app
    sys.exit("Blender not found. Set BLENDER_BIN to the local Blender executable.")


def main():
    args = sys.argv[1:]
    if args == ["encode"]:
        return encode()
    if len(args) > 2 or (args and not args[0].endswith(".png")):
        sys.exit(__doc__)
    try:
        turn = float(args[1]) if len(args) > 1 else 0.95
        if not math.isfinite(turn):
            raise ValueError
    except ValueError:
        sys.exit("turn must be a finite number (normally 0..1)")
    if not MESH.is_file():
        sys.exit(f"mesh not found: {MESH}")
    config = {
        "mesh": str(MESH), "frames_dir": str(frames), "frames": FRAMES,
        "fps": FPS, "size": STILL_SIZE if args else SIZE,
        "samples": STILL_SAMPLES if args else SAMPLES,
        "output": str(Path(args[0]).resolve()) if args else None,
        "turn": turn,
    }
    subprocess.run(
        [blender_executable(), "--background", "--factory-startup",
         "--python-exit-code", "1", "--python", str(here / "astrobunny_blender.py"),
         "--", json.dumps(config)],
        check=True,
    )
    if not args:
        encode()


if __name__ == "__main__":
    main()
