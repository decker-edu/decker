# Whiteboard Plugin

This plugin adds an interactive board to [reveal.js](https://github.com/hakimel/reveal.js/). 
It was inspired by and initially based on version 0.6 of 
[Asvin Goel's chalkboard plugin](https://github.com/rajgoel/reveal.js-plugins/). 
Using this plugin, you can draw on your to add annotations, and you can append empty pages at the bottom of each slide, e.g., for longer derivations or more complex drawings. 


## Features

- Low-latency drawing by exploiting coalesced pointer events 
  (thanks to Martin Heistermann, Bern University).
- Crisp and resolution-independent annotations due to vector-based SVG rendering.
- Quadratic splines with endpoint interpolation yield smooth pen strokes.
- Support for multiple pen colors and stroke widths.
- Annotations can be exported to PDF (see [reveal.js PDF export](https://github.com/hakimel/reveal.js/#pdf-export)). 
- Automatic hiding of mouse cursor after 1 second.
- Automatic saving when leaving the presentation, or a warning about unsaved annotations.


## Requirements

The whiteboard plugin requires a browser that supports [pointer events](https://caniuse.com/#feat=pointer) and that for optimal performance should also support [coalesced pointer events](https://caniuse.com/#feat=mdn-api_pointerevent_getcoalescedevents). Exporting additional whiteboard pages to PDF requires `pdfMaxPagesPerSlide` to be set to a sufficiently large value.

The plugin was tested on these configurations:

- Lenovo X1 Yoga running Linux
- MacBookPro+iPad with Apple Sidecar
- MacBookPro+iPad with [Astropad](https://astropad.com/)
- MacBookPro with Wacom Cintiq


## Usage

In Decker, the whiteboard only works in presenter mode (press `P` three times). The toggle button is in the lower left corner. While the whiteboard is on, that corner shows the current tool, and a click on it opens the panel with these buttons, in groups from bottom to top:

- **On/off:** toggle the whiteboard.
- **Tools:**
  - Pen. A click on the selected pen, marked by a small corner triangle, opens its colors and widths.
  - Eraser. You can also erase in pen mode with the middle mouse button or the eraser tip of a stylus.
  - Laser pointer. You can also trigger it in pen mode with the right mouse button or the button of a stylus.
- **Edit:**
  - Undo the last action (up to 100 steps).
  - Redo the last undone action.
  - Delete annotations, on the current slide or on all slides. Only the first can be undone.
- **Page:**
  - Add a whiteboard page to the bottom of the current slide.
  - Toggle background grid on/off for the additional whiteboard pages. The button is disabled while the slide has none.
- **File:** save the annotations now. The button also shows the save status: a dot for unsaved changes, red when saving failed. A failed save stays visible even when the panel is closed; click it to try again.

We also have the following keyboard shortcuts:

- `w` toggles the whiteboard on/off.
- `e` toggles the eraser, `l` the laser pointer.
- `1` to `7` select a pen color, `8`, `9` and `0` a pen width. Both switch to the pen.
- `Ctrl+z` or `Cmd+z` undoes the last action, `Ctrl+Shift+z` or `Cmd+Shift+z` (also `Ctrl+y`) redoes it.
- Holding `Shift` while drawing makes the stroke a straight line from its start to the pointer. Releasing the pen or mouse with `Shift` still held keeps the stroke open as a polygon: each further click adds a corner. Releasing `Shift`, or a click without it, finishes the polygon; a double-click finishes and closes it.
- Holding `Alt` (`Option` on macOS) while drawing closes a pen or laser stroke and fills it with a transparent version of its color. The eraser also removes a filled stroke when touching its area.
- Starting the eraser with `Alt` draws a closed outline instead, and erases all strokes that lie completely inside it.
- `Delete` asks whether to delete the annotations on the current slide or on all slides.

Saving uploads `<deck>-annot.json` to the Decker server, which puts it next to the source of the deck, from where the next build copies it to `public/`. Without the local Decker server (`decker --server`), or if the upload fails, the file goes to your browser's download directory instead, and you have to copy it there yourself.

With automatic saving (option `autosave`, on by default), this happens when you leave the presentation, not on every change. Without it, the browser warns about unsaved annotations when you leave.

## Options

Set these below the meta data key `whiteboard`:

- `colors`: the list of pen colors. Key `1` picks the first color, keys `2` to `7` the 10th to 15th; keys without such a color do nothing.
- `autosave`: save when leaving the presentation, default is `true`.
- `autotoggle`: turn on when a stylus hovers over the slide, default is `false`.
- `lasercolor`: color of the laser pointer, its strokes and the lightsaber, any CSS color (also `var(...)`), default is `red`.
- `lightsaber`: show a lightsaber instead of the laser pointer's dot, default is `false`. While hovering, its blade tip floats slightly above the pointer position; drawing a laser stroke pushes the blade into the slide. It can be adjusted by these CSS variables of `#whiteboardLightsaber`: `--saber-size` (size factor, default `0.5`), `--saber-color` (default: `lasercolor`), `--saber-tilt` (tilt out of the screen, default `55deg`), `--saber-perspective` (viewing distance, smaller is stronger perspective, default 2000 units compared to the 200 unit blade), `--gap` (how far the hovering tip stays above the slide) and `--depth` (how far the pressed blade enters it).

## License

MIT licensed

Copyright (C) 2016 Asvin Goel\
Copyright (C) 2017-2020 Mario Botsch

