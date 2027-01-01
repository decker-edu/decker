# Zoom Plugin

This is a slightly modified version the original [zoom plugin](https://github.com/hakimel/reveal.js/tree/master/plugin/zoom-js). It properly handles reveal's slide scaling and zooms in all the way to scale the clicked element to (almost) full-screen size.

Zooming in and out is triggered by a triple-click (default) or an Alt-click, configured in `decker.yaml`:

```yaml
zoom:
  trigger: "tripleClick" # or "altClick"
  max: 100 # maximum zoom factor
```

Clicks in text fields, buttons, editable code and on the active whiteboard never zoom. **Esc**, a slide change, or resizing the window zoom out again.

## License

Copyright (C) 2011-2014 Hakim El Hattab, http://hakim.se
Modifed by Mario Botsch, 2018
