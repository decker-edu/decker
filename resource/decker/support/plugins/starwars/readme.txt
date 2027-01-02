StarWars plugin for Decker / Reveal.js
======================================

A Star Wars theme for Decker slide decks:

- Space background: all slides are shown as frosted glass in front of a
  starfield that you are slowly flying through.
- Opening crawl: slides with class "starwars" show their content as a yellow
  text crawl that scrolls up into the distance, like the opening of the films.
  A mouse click on the slide pauses / resumes the crawl.
- Hyperspace jump: moving forward to a section slide (class "section", or
  only a level-1 heading), the stars stretch into streaks, a ride through
  hyperspace, and the section title zooms in when dropping out of it.
- Death Star: every few minutes, the Death Star drifts slowly through the
  star background, behind the slides, turning around its axis (a video,
  see below).
- Astronaut bunny: instead of the Death Star, sometimes an astronaut bunny
  in a space suit floats by in the same way, a bit closer and faster,
  turning and tumbling weightlessly, with a blinking antenna lamp (a video,
  see below). Only one of the two is in the sky at a time.
- Dark mode: the deck is always shown in dark mode, overriding "colorscheme"
  in decker.yaml and the viewer's color mode (the color toggle in the menu is
  disabled). Other decks keep their color mode.
- Whiteboard: the laser pointer becomes a lightsaber (whiteboard.lightsaber =
  true; this always overrides the value in decker.yaml).
  Laser strokes "cool off": only the tip at the lightsaber is bright,
  and it cools down, too, when the stroke is finished.
- Webcam: with a green screen (explain.useGreenScreen: true), the webcam video
  shows the presenter in front of background.jpg (this always overrides
  explain.greenScreenBackground in decker.yaml), framed by a glowing blue
  border that matches the light lines of the image, and slightly tinted in
  blue. On the first and last slide, the presenter is shown without
  background as a flickering blue hologram with scanlines and jitter, like
  in the first Star Wars films. Turning the camera on / off there starts /
  ends the transmission with an animation. With "camera-background: false"
  (see Parameters), there is no background and no border, and the presenter
  is a hologram on all slides (in the square panel in the corner; the
  transmission animation is still only used on the first and last slide).

- Blue highlights: links, <strong> text and h1 headers are light blue and
  glow (links on hover), and so do the menu / navigation buttons on hover.

None of this is applied in the PDF export. In handout mode, only the space
background, the glass slides, the blue highlights, the Death Star and the
astronaut bunny are used.


Installation
------------

The plugin is part of Decker's base resources, so it is available in all
resource packs that use Decker's deck-plugins.html (decker, mono and
tudo), and nothing needs to be copied or registered. To enable it, add the following to
decker.yaml:

  decker-plugins:
    starwars: true

Without it, the plugin is not loaded. Instead of decker.yaml, this can also
go into the YAML header of a single deck, so that only this deck uses the
theme.

Do not add the plugin to "reveal-plugins" as well, or it is initialized
twice.


Usage
-----

Give a slide the class "starwars" to turn it into an opening crawl:

  # Episode X: Decker is cool {.starwars}

  - Decker is a cool tool for eLearning
  - It builds on Reveal.js and Pandoc

The heading and content keep their normal layout; they are only colored
yellow, tilted, and scrolled. A click on the slide pauses / resumes the crawl;
leaving the slide resets it.


Parameters
----------

All parameters are optional. Set them in decker.yaml below the key
"starwars" (in addition to "decker-plugins.starwars: true"); except for hyperspace, deathstar,
astrobunny, camera-background and camera-tint, each value overrides the CSS variable
--sw-<name> (see :root in starwars.css). The defaults are:

  starwars:
    # space background and glass slides
    travel-duration: 240s   # lifetime of one star layer (smaller = faster flight)
    slide-opacity: 85%      # opacity of the glass slide area above the stars
    slide-blur: 1px         # frosted glass: blur of the stars behind the slides
    slide-glow: 1.4         # brightens the blurred stars behind the slides

    # opening crawl
    yellow: "#ffe81f"       # text color of the crawl
    duration: 60s           # duration of one crawl
    tilt: 25deg             # tilt of the text plane
    perspective: 800px      # smaller = stronger perspective
    distance: 3600px        # how far the text travels after leaving the bottom

    # hyperspace jump before section slides
    hyperspace-duration: 1s
    hyperspace: true        # false: no hyperspace jump

    # Death Star drifting through the stars now and then
    deathstar: true         # false: no Death Star
    astrobunny: true        # false: no astronaut bunny

    # webcam panel
    glow-duration: 3s       # dim -> bright time of the pulsing border glow
    hologram: "#6ec3ff"     # glow of the camera hologram
    hologram-glow: 24px     # width of the hologram's outer glow
    scan-period: 5px        # distance between the hologram's scanlines
    scan-dim: 0.7           # opacity of the dark scanlines (1 = invisible)
    camera-background: true # false: no background, hologram on all slides
    camera-tint: 0.25        # blue tint of the camera with background (0 = none)

    # whiteboard laser strokes: hot at the lightsaber, cooling off towards
    # their start (via whiteboard.lasercolor in between); by default both
    # are derived from whiteboard.lasercolor, so any laser color works
    laser-hot: "#eef8ff"    # default: almost white, tinted by the laser color
    laser-cool: "#306e92"   # default: the laser color, darker
    laser-core: "#b4d6ea"   # bright core line; default: laser color, lighter
    laser-cooling: 30       # length of the hot zone behind the tip (stroke widths)
    laser-cooldown: 1s      # the tip cools down when the stroke is finished


Files
-----

  starwars.js           the plugin (sets the defaults described above, loads the CSS,
                        handles clicks on crawl slides)
  starwars.css          all styles: space background, glass slides, blue
                        highlights, opening crawl, webcam border, hyperspace
                        jump, Death Star and astronaut bunny
  background.jpg        webcam background (see below)
  deathstar.webm        the turning Death Star, VP9 with alpha (see below)
  deathstar.mov         the same, HEVC with alpha (for Safari)
  astrobunny.webm       the astronaut bunny, VP9 with alpha (see below)
  astrobunny.mov        the same, HEVC with alpha (for Safari)
  readme.txt            this file

The generators of these files are in resource/decker/starwars of the Decker
repository (not part of the support files); the commands below are run
there. They write into this folder.

  make-background.py    generates background.jpg (Python 3, numpy, Pillow)
  make-deathstar.py     renders the Death Star videos (Blender, ffmpeg)
  make-astrobunny.py    renders the bunny videos (starts Blender, then ffmpeg)
  astrobunny_blender.py the Blender scene, run by make-astrobunny.py
  stanford-bunny.obj    the Stanford Bunny mesh, input of make-astrobunny.py


Webcam background image
-----------------------

background.jpg is an original image, generated by make-background.py: dark
space with stars and a faint nebula, crossed by glowing blue light lines.
The light lines are mirror-symmetric around the vertical center, with a
dominant horizon; the nebula sits near the left and right edges, since the
center of the webcam image is covered by the presenter. It may be published
together with the slides.

Each random seed gives a different layout (arcs, ribbons, loops, stars,
nebula). The installed image uses seed 12:

  python3 make-background.py ../support/plugins/starwars/background.jpg   # seed 12
  python3 make-background.py background.jpg -s 9     # another layout
  python3 make-background.py variant.jpg -n 6         # variant-12.jpg ... variant-17.jpg

The look (and the colors of the webcam border in starwars.css) is inspired by
an official Star Wars virtual background from StarWars.com:

  "Take Virtual Calls from A Galaxy Far, Far Away with These Star Wars
  Backgrounds", StarWars.com Team, May 15, 2026
  https://www.starwars.com/news/star-wars-backgrounds

Those images are TM & (c) Lucasfilm Ltd. The article offers them for video
calls but grants no license; StarWars.com is governed by the Disney Terms of
Use (https://disneytermsofuse.com/), which allow "personal, noncommercial use"
only and give "no right to reproduce, distribute, communicate to the public,
make available to the public" the content (Section 2). So do not put such a
downloaded image into this folder if the slides (and thus this folder) are
published.


Death Star video
----------------

deathstar.webm / deathstar.mov are an original rendering, made by
make-deathstar.py with Blender (4.2 or newer): a sphere with an equatorial
trench and a concave dish cut in, panels in latitude bands as procedural
textures with slight ridges where the large panels meet, a row of small light
windows in the trench, lit by the sun from the upper left and faint
starlight (the night side is dark), turning once around
its slightly tilted axis in 120 s (1440 frames, 12 fps, 320 px), path traced
with Cycles (global illumination with 4 bounces, 64 samples, denoised, AgX
tone mapping) on a transparent background, on the GPU if there is one.
ffmpeg encodes the frames as seamless loops with alpha channel: VP9 / WebM
for Chrome and Firefox, HEVC / MOV for Safari (the HEVC encoder needs
macOS). The frames are kept in deathstar-frames in the temporary folder, so
the videos can be encoded again without rendering. starwars.js can change
the speed of the rotation by the playback rate (DEATHSTAR_SPIN).

  blender -b -P make-deathstar.py                  # render, encode (~5 min on M4 Max GPU)
  blender -b -P make-deathstar.py -- encode        # encode the kept frames
  blender -b -P make-deathstar.py -- preview.png   # one still image


Astronaut bunny video
---------------------

astrobunny.webm / astrobunny.mov are an original rendering, made by
make-astrobunny.py with Blender (4.2 or newer): the Stanford Bunny (see
below) dressed as an astronaut, in a gray suit with orange cuffs and stripes,
dark boots and a backpack with an antenna, whose red lamp blinks every 2 s;
its head is in a round helmet with an orange rim and a thin, reflective
visor, through which the brown fur of the face is visible. The ears poke
through the helmet, covered by the suit. It turns once in 24 s (288 frames,
12 fps, 320 px), seen by an orthographic camera that wobbles slightly, lit by
the sun from the upper left (as the Death Star), a soft blue fill light and
a softbox reflected in the visor; path traced with Cycles (8 bounces, 64
samples, denoised, AgX tone mapping) on a transparent background, on the
GPU (Metal on macOS, else OptiX, CUDA, HIP or oneAPI; it stops with an error
if there is none). ffmpeg encodes the frames as seamless loops with alpha
channel, as for the Death Star (the HEVC encoder needs macOS). The frames are
kept in astrobunny-frames in the temporary folder, so the videos can be
encoded again without rendering. The geometry, materials and lights are in
astrobunny_blender.py; make-astrobunny.py finds Blender (on the PATH, in
/Applications/Blender.app, or in BLENDER_BIN), runs it with that script and
encodes the videos. starwars.js sets size, speed and paths of its flights
(DRIFTERS.astrobunny).

  python3 make-astrobunny.py                       # render, encode
  python3 make-astrobunny.py encode                # encode the kept frames
  python3 make-astrobunny.py preview.png           # one still image (640 px)
  python3 make-astrobunny.py preview.png 0.25      # ... after a quarter turn

stanford-bunny.obj is the reconstructed Stanford Bunny (bun_zipper: 35947
vertices, 69451 triangles, converted to OBJ by MeshLab), from the Stanford 3D
Scanning Repository of the Stanford University Computer Graphics Laboratory:

  https://graphics.stanford.edu/data/3Dscanrep/
  G. Turk, M. Levoy: Zippered Polygon Meshes from Range Images. SIGGRAPH 1994

The repository asks to acknowledge the source (this section does), allows
use for research purposes and free redistribution, and allows publishing
images made with the models with credit to the Stanford Computer Graphics
Laboratory, but not for commercial purposes or in a product for sale without
its permission. The bunny is exempt from its restrictions on modifying and
animating the models ("You can do anything you want to the Stanford bunny or
the armadillo."). So the mesh and the videos may be published with
non-commercial slides, crediting the Stanford Computer Graphics Laboratory.
