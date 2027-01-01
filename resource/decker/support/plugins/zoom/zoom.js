//
// Based on zoom.js plugin of reveal.js
// modified to correctly handle reveal's scaling
//          to react on triple-click or alt-click
//          to remove (unused) panning code
//

/*!
 * zoom.js 0.3 (modified for use with reveal.js)
 * http://lab.hakim.se/zoom-js
 * MIT licensed
 *
 * Copyright (C) 2011-2014 Hakim El Hattab, http://hakim.se
 */

// The current zoom level (scale)
let zoomLevel = 1;

// maximum allowed zoom factor (config: zoom.max)
let maxZoomLevel = 100;

// triggers (config: zoom.trigger)
const TRIGGERS = ["tripleClick", "altClick"];
const DEFAULT_TRIGGER = "tripleClick";

// Clicks on these elements edit or operate something: they never zoom.
// The whiteboard's drawing layer only receives clicks while it is active.
const NO_ZOOM =
  "input, textarea, select, button, [contenteditable]:not([contenteditable='false']), svg.whiteboard";

/**
 * Applies the CSS required to zoom in
 *
 * @param {Object} rect
 * @param {Number} scale
 */
function magnify(rect, scale) {
  // Reset
  if (scale === 1) {
    document.body.style.transform = "";
  }

  // Scale
  else {
    // Ensure a width/height is set
    rect.width = rect.width || 1;
    rect.height = rect.height || 1;

    // Center the rect within the zoomed viewport
    rect.x *= scale;
    rect.y *= scale;
    rect.x -= (window.innerWidth - rect.width * scale) / 2;
    rect.y -= (window.innerHeight - rect.height * scale) / 2;

    document.body.style.transformOrigin = "0px 0px";
    document.body.style.transform =
      "translate(" + -rect.x + "px," + -rect.y + "px) scale(" + scale + ")";
  }

  zoomLevel = scale;
}

function isZoomed() {
  return zoomLevel !== 1;
}

/**
 * Zooms in on an HTML element, or out if already zoomed in.
 *
 * @param element: HTML element to zoom in on
 */
function zoomTo(element) {
  // Due to an implementation limitation we can't zoom in
  // to another element without zooming out first
  if (isZoomed()) {
    zoomOut();
    return;
  }

  // Space around the zoomed in element to leave on screen
  const padding = 5;
  const bounds = element.getBoundingClientRect();
  const rect = {
    x: Math.round(bounds.left - padding),
    y: Math.round(bounds.top - padding),
    width: Math.round(bounds.width + padding * 2),
    height: Math.round(bounds.height + padding * 2),
  };

  const scale = Math.max(
    Math.min(
      window.innerWidth / rect.width,
      window.innerHeight / rect.height,
      maxZoomLevel
    ),
    1
  );

  if (scale > 1) magnify(rect, scale);
}

// zoom out to normal scale
function zoomOut() {
  magnify({ x: 0, y: 0 }, 1);
}

const Plugin = {
  id: "zoom",

  init: function (reveal) {
    // The easing that will be applied when we zoom in/out
    document.body.style.transition = "transform 0.8s ease";

    // read config
    const config = Decker.meta.zoom;
    let trigger = config?.trigger || DEFAULT_TRIGGER;
    if (!TRIGGERS.includes(trigger)) {
      console.warn(
        `Zoom plugin: unsupported trigger "${trigger}", using "${DEFAULT_TRIGGER}" ` +
          `(supported: ${TRIGGERS.join(", ")})`
      );
      trigger = DEFAULT_TRIGGER;
    }
    maxZoomLevel = config?.max || 100;

    reveal.getSlidesElement().addEventListener("mousedown", (event) => {
      if (event.button !== 0) return;
      const triggered =
        trigger === "tripleClick" ? event.detail === 3 : event.altKey;
      if (!triggered || event.target.closest(NO_ZOOM)) return;

      // zoom to the clicked element; for a part of an SVG (or MathJax
      // formula) zoom to the whole SVG
      zoomTo(event.target.closest("svg") || event.target);

      // stop default behavior (select line/paragraph)
      event.preventDefault();
      event.stopPropagation();
    });

    // ESC zooms out. Registered for the capture phase, i.e., before Reveal's
    // key handling, such that it does not also toggle the overview.
    window.addEventListener(
      "keydown",
      (event) => {
        if (event.key === "Escape" && isZoomed()) {
          zoomOut();
          event.preventDefault();
          event.stopPropagation();
        }
      },
      true
    );

    // the zoomed view was computed for the old window size
    reveal.on("resize", () => {
      if (isZoomed()) zoomOut();
    });

    reveal.on("slidechanged", () => {
      if (isZoomed()) zoomOut();
    });
  },
};

export default Plugin;
