StarWars plugin for Decker / Reveal.js
======================================

A Star Wars theme for Decker slide decks:

- Space background: all slides are shown as frosted glass in front of a
  starfield that you are slowly flying through.
- Opening crawl: slides with class "starwars" show their content as a yellow
  text crawl that scrolls up into the distance, like the opening of the films.
  A mouse click on the slide pauses / resumes the crawl. The mouse cursor is
  a lightsaber on these slides.
- Hyperspace jump: moving forward to a section slide (class "section", or
  only a level-1 heading), the stars stretch into streaks, a ride through
  hyperspace, and the section title zooms in when dropping out of it.
- Dark mode: the deck is always shown in dark mode, overriding the viewer's
  system setting and any color mode toggled in the menu earlier in the browser
  session (unless decker.yaml sets "colorscheme").
- Whiteboard: the laser pointer becomes a lightsaber
  in a slightly darker blue than the webcam border (whiteboard.lightsaber = true,
  whiteboard.lasercolor = #64a6cf; these always override the values in
  decker.yaml).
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
background, the glass slides and the blue highlights are used.


Installation
------------

The plugin is part of the "tudo" resource pack, so nothing needs to be
copied or registered. To enable it, add the following to decker.yaml:

  starwars: true

Parameters below "starwars" (see below) enable the plugin, too. Without
either, the plugin is not loaded. Instead of decker.yaml, "starwars" can also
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
"starwars" (instead of "starwars: true"); except for hyperspace,
camera-background and camera-tint, each value overrides the CSS variable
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
                        highlights, opening crawl, lightsaber cursor, webcam
                        border, hyperspace jump
  background.jpg        webcam background (see below)
  make-background.py    generates background.jpg (Python 3, numpy, Pillow)
  readme.txt            this file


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

  python3 make-background.py background.jpg          # seed 12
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
