/*****************************************************************
 *
 *  Board editing for the whiteboard plugin: pen and laser strokes,
 *  polygons, eraser and lasso, clearing the board, undo and redo.
 *
 *  The plugin (whiteboard.js) dispatches pointer input and handles
 *  GUI, cursors, pointer capture, board setup, and saving.
 *  It passes its state and callbacks to initBoard().
 *
 *  License: MIT license
 *
 ******************************************************************/

const SVG_NS = "http://www.w3.org/2000/svg";

// minimal distance (board pixels) between successive points of a stroke
const STROKE_STEP_THRESHOLD = 2;

// polygon corners closer than this (board pixels) count as the same spot:
// no new corner, and the second click of a double-click
const SAME_SPOT_DISTANCE = 8;

// opacity of the fill of closed pen strokes (drawn with Alt)
const FILL_OPACITY = 0.25;

// width of laser strokes, scaled like the slide
const LASER_WIDTH = 3;

// maximal number of undo and redo steps
const UNDO_BUFFER_SIZE = 100;

/*
 * settings and callbacks of the plugin, see initBoard():
 *   page             slide dimensions { width, height }
 *   changed()        board content changed (has to be saved)
 *   historyChanged() undo/redo history changed
 */
let ctx;

// whiteboard SVG of the current slide (see setBoard)
let svg = null;

// Reveal's slide scale, for the width of laser strokes (see setScale)
let scale = 1;

// active stroke (pen or laser) and its points
let stroke = null;
let points = null;
let isLaserStroke = false;

// laser strokes are drawn on their own layer over the whole viewport,
// such that they are not clipped at the slide boundary
let laserLayer = null;

// eraser with Alt: closed lasso, erases all strokes inside it
// ({ path on laser layer, board points, laser layer points })
let lasso = null;

// Shift + pointer up keeps the stroke open as a polygon:
// { vertices (fixed corners), vertexPending (pointer down for the next
//   corner), lastAdded (last pointer up added a corner) };
// finished by a pointer up without Shift, or by releasing Shift
let polygon = null;

// eraser swipe: undo entry pushed, last eraser position
let eraserUndo = false;
let eraserPoint = null;

// geometry of finished strokes (bounding box, length), computed on demand
// for the eraser; strokes do not change once finished, and undo/redo
// creates new path elements, such that entries never get stale
const strokeGeometry = new WeakMap();

// SVG snapshots for undo/redo: { action, svg },
// undo: SVG before the action, redo: SVG after it;
// actions: "paint_stroke", "erase_stroke", "clear_slide"
let undoHistory = [];
let redoHistory = [];

export function initBoard(context) {
  ctx = context;
}

// the board to edit: whiteboard SVG of the current slide
export function setBoard(board) {
  svg = board;
}

// Reveal's slide scale: laser strokes are drawn in screen coordinates,
// outside the (scaled) slide, but their width should scale like the slide
export function setScale(slideScale) {
  scale = slideScale;
}

/*
 * what is going on: "polygon" (open polygon), "lasso" (eraser lasso),
 * "stroke" (pen or laser stroke), or null
 */
export function activity() {
  if (polygon) return "polygon";
  if (lasso) return "lasso";
  if (stroke) return "stroke";
  return null;
}

// is the active stroke (or open polygon) a laser stroke?
export function isLaser() {
  return isLaserStroke;
}

/*****************************************************************
 * Laser layer
 ******************************************************************/

// create the layer for laser strokes (fixed, covers the whole viewport)
export function createLaserLayer(viewport) {
  laserLayer = document.createElementNS(SVG_NS, "svg");
  laserLayer.id = "whiteboardLaserLayer";
  viewport.appendChild(laserLayer);
}

// remove all laser strokes
export function clearLaserStrokes() {
  laserLayer?.replaceChildren();
}

// put a path on the laser layer, with a width that scales like the slide
function makeLaserStroke(path) {
  path.classList.add("laser");
  path.style.strokeWidth = LASER_WIDTH * scale + "px";
  laserLayer.appendChild(path);
}

/*****************************************************************
 * Geometry helper functions
 ******************************************************************/

function clamp(value, min, max) {
  return Math.min(Math.max(value, min), max);
}

// Euclidean distance between points p and q
function distance(p, q) {
  const dx = p[0] - q[0];
  const dy = p[1] - q[1];
  return Math.sqrt(dx * dx + dy * dy);
}

// compute midpoint between p0 and p1
function center(p0, p1) {
  return [0.5 * (p0[0] + p1[0]), 0.5 * (p0[1] + p1[1])];
}

// return string representation of point p (one decimal digit)
function printPoint(p) {
  return p[0].toFixed(1) + " " + p[1].toFixed(1);
}

// distance of point p to the line segment from a to b
function distanceToSegment(p, a, b) {
  const abx = b[0] - a[0];
  const aby = b[1] - a[1];
  const len2 = abx * abx + aby * aby;
  const t =
    len2 > 0
      ? clamp(((p[0] - a[0]) * abx + (p[1] - a[1]) * aby) / len2, 0, 1)
      : 0;
  return distance(p, [a[0] + t * abx, a[1] + t * aby]);
}

// even-odd rule: count crossings of a ray from the point to the right
function isPointInPolygon([x, y], polygon) {
  let inside = false;
  for (let i = 0, j = polygon.length - 1; i < polygon.length; j = i++) {
    const [xi, yi] = polygon[i];
    const [xj, yj] = polygon[j];
    if (yi > y !== yj > y && x < ((xj - xi) * (y - yi)) / (yj - yi) + xi) {
      inside = !inside;
    }
  }
  return inside;
}

/*
 * position of a pointer event on the laser layer: its client position,
 * mapped through the layer's transform (the zoom plugin scales the body);
 * also places the lightsaber, which lives in the same viewport
 */
export function laserPoint(evt) {
  const ctm = laserLayer.getScreenCTM();
  if (!ctm) return [evt.clientX, evt.clientY];
  const p = new DOMPoint(evt.clientX, evt.clientY).matrixTransform(
    ctm.inverse()
  );
  return [p.x, p.y];
}

/*
 * stroke coordinates of a pointer event:
 * laser on the laser layer, pen in board coordinates clamped to the board
 * (the captured pointer may leave the board, but pen strokes must not:
 * they would be invisible, and points below the board would add pages)
 */
function eventPoint(evt) {
  if (isLaserStroke) return laserPoint(evt);
  const boardHeight = parseFloat(svg.style.height) || ctx.page.height;
  return [
    clamp(evt.offsetX, 0, ctx.page.width),
    clamp(evt.offsetY, 0, boardHeight)
  ];
}

// the event and its coalesced events (all positions since the last event)
function coalescedEvents(evt) {
  const events = evt.getCoalescedEvents?.() ?? [];
  return events.length ? events : [evt];
}

/*****************************************************************
 * Rendering strokes
 ******************************************************************/

// convert points to quadratic Bezier spline
function renderStroke(points, stroke) {
  const n = points.length;
  if (n < 2) {
    return;
  }

  let path = "";
  let c;

  path += "M " + printPoint(points[0]);
  path += " L " + printPoint(center(points[0], points[1]));

  if (n > 2) {
    path += " Q ";
    for (let i = 1; i < points.length - 1; ++i) {
      c = center(points[i], points[i + 1]);
      path += " " + printPoint(points[i]) + " " + printPoint(c);
    }
  }

  path += " L " + printPoint(points[n - 1]);

  // filled strokes are closed
  if (stroke.classList.contains("filled")) path += " Z";

  stroke.setAttribute("d", path);
}

/*
 * Alt: close a stroke and fill it, pen strokes with the pen color
 * (inline style, such that it is saved with the annotations),
 * laser strokes by CSS
 */
function setFilled(stroke, filled) {
  stroke.classList.toggle("filled", filled);
  if (isLaserStroke) return;
  stroke.style.fill = filled ? stroke.style.stroke : "";
  stroke.style.fillOpacity = filled ? FILL_OPACITY : "";
}

/*
 * show the board's border while a pen stroke is close to it
 * (point in board coordinates, clamped to the board)
 */
function updateEdgeHint(point) {
  const { width, height } = ctx.page;
  const boardHeight = parseFloat(svg.style.height) || height;
  const [x, y] = point;
  const hint_distance = width * 0.1;
  const near =
    x < hint_distance ||
    y < hint_distance ||
    x > width - hint_distance ||
    y > boardHeight - hint_distance;
  svg.classList.toggle("near-edge", near);
}

function hideEdgeHint() {
  svg?.classList.remove("near-edge");
}

/*****************************************************************
 * Start, continue, and stop a stroke (pen or laser)
 ******************************************************************/

/*
 * start a stroke at the event's position;
 * pen: color, width, and fragment index (shown from this fragment on),
 * laser: on the laser layer, width scaled like the slide, not saved, fades out
 */
export function startStroke(
  evt,
  { laser = false, color, width, fragment } = {}
) {
  // don't start stroke if one is still active
  if (stroke) return;

  isLaserStroke = laser;
  const point = eventPoint(evt);

  // add stroke to laser layer or to SVG
  stroke = document.createElementNS(SVG_NS, "path");
  if (isLaserStroke) {
    makeLaserStroke(stroke);
  } else {
    // Snapshot the board before inserting the new stroke.
    pushUndoHistory("paint_stroke");
    svg.appendChild(stroke);
    stroke.style.stroke = color;
    stroke.style.strokeWidth = width + "px";

    // add fragment index to stroke
    if (fragment != undefined) {
      stroke.setAttribute("data-frag", fragment);
    }
  }

  setFilled(stroke, evt.altKey);

  // add point, convert to Bezier spline
  points = [point, point];
  renderStroke(points, stroke);
  if (!isLaserStroke) updateEdgeHint(point);
}

/*
 * continue the active stroke:
 * append pointer positions to active stroke
 */
export function continueStroke(evt) {
  // we need an active stroke
  if (!stroke) return;

  for (const e of coalescedEvents(evt)) {
    if (e.buttons > 0) {
      const newPoint = eventPoint(e);
      const oldPoint = points[points.length - 1];

      // only do something if pointer position changed
      if (distance(newPoint, oldPoint) > STROKE_STEP_THRESHOLD) {
        points.push(newPoint);
      }
    }
  }

  // Shift: straight line from the stroke's start to the current point
  if (evt.shiftKey) points = [points[0], points[points.length - 1]];

  // Alt: closed and filled stroke
  setFilled(stroke, evt.altKey);

  // update svg stroke
  renderStroke(points, stroke);
  if (!isLaserStroke) updateEdgeHint(points[points.length - 1]);
}

/*
 * stop current stroke (with the final position of a pointerup event),
 * and reset all drawing state (also polygon, lasso, eraser swipe)
 */
export function stopStroke(evt) {
  if (stroke) {
    // Preserve the release position even below the movement threshold.
    if (evt?.type === "pointerup") {
      const finalPoint = eventPoint(evt);
      if (polygon) {
        points = polygonPoints(finalPoint);
      } else {
        points.push(finalPoint);
        if (evt.shiftKey) points = [points[0], points[points.length - 1]];
      }
      setFilled(stroke, evt.altKey);
      renderStroke(points, stroke);
    } else if (polygon) {
      // drop the line to the pointer, keep the corners
      points = polygonPoints();
      renderStroke(points, stroke);
    }

    // laser stroke fades out (see CSS transition), then is removed;
    // new pen stroke -> we have to save (laser strokes are never saved)
    if (isLaserStroke) {
      const laserStroke = stroke;
      laserStroke.style.opacity = "0";
      setTimeout(() => laserStroke.remove(), 3000);
    } else {
      ctx.changed();
    }
  }

  // Always reset drawing state, including on interrupted input.
  stroke = null;
  points = null;
  isLaserStroke = false;
  polygon = null;
  endErase();
  hideEdgeHint();
  cancelEraserLasso();
}

/*****************************************************************
 * Polygons (Shift + pointer up)
 ******************************************************************/

/*
 * polygon corners, optionally followed by the current pointer position;
 * every point is doubled, such that each quadratic Bezier segment of
 * renderStroke has its control point at one of its ends, i.e., is a
 * straight line (sharp corners)
 */
function polygonPoints(current) {
  const pts = polygon.vertices.flatMap((v) => [v, v]);
  if (current) pts.push(current, current);
  return pts;
}

// pointer down on an open polygon: begins the next corner
// (placed by addPolygonVertex on pointer up)
export function beginPolygonVertex() {
  if (polygon) polygon.vertexPending = true;
}

// pointer up with Shift: add a corner, keep the stroke open
export function addPolygonVertex(evt) {
  if (!stroke) return;
  if (!polygon) {
    polygon = {
      vertices: [points[0]],
      vertexPending: false,
      lastAdded: false
    };
  }
  polygon.vertexPending = false;
  const point = eventPoint(evt);
  const last = polygon.vertices[polygon.vertices.length - 1];
  polygon.lastAdded = distance(point, last) > SAME_SPOT_DISTANCE;
  if (polygon.lastAdded) polygon.vertices.push(point);
  points = polygonPoints();
  setFilled(stroke, evt.altKey);
  renderStroke(points, stroke);
}

// pointer moves (hovering or pressed): preview of the edge
// from the last corner to the pointer
export function previewPolygonEdge(evt) {
  if (!polygon) return;
  const point = eventPoint(evt);
  points = polygonPoints(point);
  setFilled(stroke, evt.altKey);
  renderStroke(points, stroke);
  if (!isLaserStroke) updateEdgeHint(point);
}

// Shift released (or window lost focus) between corners
export function finishPolygon() {
  if (polygon && !polygon.vertexPending) stopStroke();
}

// double-click: close the polygon (first corner as last one) and finish it;
// only if its second click hit the same spot, i.e., did not add a corner
// (the browser also reports two quick clicks at different corners as
// double-click, in particular for a stylus)
export function closePolygon() {
  if (!polygon || polygon.lastAdded) return;
  polygon.vertices.push(polygon.vertices[0]);
  stopStroke();
}

/*****************************************************************
 * Eraser
 ******************************************************************/

// strokes the eraser can hit: not those hidden until a later fragment
function visibleStrokes() {
  return Array.from(svg.querySelectorAll("path")).filter(
    (stroke) => stroke.style.visibility !== "hidden"
  );
}

// cached bounding box and length of a finished stroke
function geometryOf(path) {
  let g = strokeGeometry.get(path);
  if (!g) {
    g = { box: path.getBBox(), length: path.getTotalLength() };
    strokeGeometry.set(path, g);
  }
  return g;
}

// does the eraser (circle of eraserRadius) touch the stroke while moving
// from a to b? (stroke width included; the stroke is sampled about every
// half eraserRadius, filled strokes are also hit inside their area)
function isStrokeErased(path, a, b, eraserRadius) {
  if (!path.hasAttribute("d")) return false;

  const { box, length } = geometryOf(path);
  const hitDistance =
    eraserRadius + (parseFloat(path.style.strokeWidth) || 0) / 2;

  // cheap reject: eraser swipe (grown by hit distance) misses the stroke's box
  if (
    Math.max(a[0], b[0]) + hitDistance < box.x ||
    Math.min(a[0], b[0]) - hitDistance > box.x + box.width ||
    Math.max(a[1], b[1]) + hitDistance < box.y ||
    Math.min(a[1], b[1]) - hitDistance > box.y + box.height
  )
    return false;

  if (
    path.classList.contains("filled") &&
    path.isPointInFill(new DOMPoint(b[0], b[1]))
  )
    return true;

  // evenly spaced samples, including both ends of the stroke
  const n = Math.ceil(length / (eraserRadius / 2));
  for (let i = 0; i <= n; ++i) {
    const p = path.getPointAtLength(n ? (i * length) / n : 0);
    if (distanceToSegment([p.x, p.y], a, b) < hitDistance) return true;
  }

  return false;
}

/*
 * erase all strokes touched by the eraser (circle of eraserRadius):
 * at all positions since the last event (coalesced events), each erasing
 * along the way from the previous one, such that fast swipes do not skip
 * strokes; a swipe lasts until endErase(), and is undone as a whole
 */
export function erase(evt, eraserRadius) {
  for (const e of coalescedEvents(evt)) {
    const point = [e.offsetX, e.offsetY];
    const from = eraserPoint ?? point;
    eraserPoint = point;

    visibleStrokes().forEach((stroke) => {
      if (isStrokeErased(stroke, from, point, eraserRadius)) {
        if (!eraserUndo) {
          pushUndoHistory("erase_stroke");
          eraserUndo = true;
        }
        stroke.remove();
        ctx.changed();
      }
    });
  }
}

// end the eraser swipe: the next erase() starts a new one
export function endErase() {
  eraserUndo = false;
  eraserPoint = null;
}

/*****************************************************************
 * Eraser lasso (Alt): collect points of a closed curve,
 * on release erase all strokes that lie completely inside
 ******************************************************************/

export function startEraserLasso(evt) {
  const path = document.createElementNS(SVG_NS, "path");
  path.classList.add("lasso");
  laserLayer.appendChild(path);
  lasso = { path: path, board: [], laser: [] };
  extendEraserLasso(evt);
}

export function extendEraserLasso(evt) {
  if (!lasso) return;
  for (const e of coalescedEvents(evt)) {
    lasso.board.push(eventPoint(e));
    lasso.laser.push(laserPoint(e));
  }
  const d = lasso.laser.map(printPoint).join(" L ");
  lasso.path.setAttribute("d", "M " + d + " Z");
}

export function finishEraserLasso() {
  if (!lasso) return;
  const polygon = lasso.board;
  cancelEraserLasso();
  if (polygon.length < 3) return;

  let erased = false;
  visibleStrokes().forEach((stroke) => {
    if (isStrokeInPolygon(stroke, polygon)) {
      if (!erased) {
        pushUndoHistory("erase_stroke");
        erased = true;
      }
      stroke.remove();
    }
  });
  if (erased) ctx.changed();
}

function cancelEraserLasso() {
  lasso?.path.remove();
  lasso = null;
}

// are all points of the stroke (sampled as for the eraser) inside the polygon?
function isStrokeInPolygon(path, polygon) {
  if (!path.hasAttribute("d")) return false;
  const length = path.getTotalLength();
  for (let s = 0; s <= length; s += 10) {
    const p = path.getPointAtLength(s);
    if (!isPointInPolygon([p.x, p.y], polygon)) return false;
  }
  return true;
}

/*****************************************************************
 * Clear board
 ******************************************************************/

// delete strokes and grid of the current board (can be undone)
export function clearBoard() {
  if (!svg) return;
  stopStroke();
  const strokes = svg.querySelectorAll("svg>path");
  const grid = svg.querySelector("svg>rect");
  if (strokes.length || grid) {
    pushUndoHistory("clear_slide");
    strokes.forEach((stroke) => stroke.remove());
    grid?.remove();
    ctx.changed();
  }
}

/*****************************************************************
 * Undo and redo (of the current board)
 ******************************************************************/

// action that undo/redo would revert (null if none)
export function undoAction() {
  return undoHistory[undoHistory.length - 1]?.action ?? null;
}

export function redoAction() {
  return redoHistory[redoHistory.length - 1]?.action ?? null;
}

export function clearHistory() {
  undoHistory = [];
  redoHistory = [];
  ctx.historyChanged();
}

// snapshot the board before a new action (which invalidates redo)
function pushUndoHistory(action) {
  undoHistory.push({ action: action, svg: svg.innerHTML });
  if (undoHistory.length > UNDO_BUFFER_SIZE) undoHistory.shift();
  redoHistory = [];
  ctx.historyChanged();
}

// restore the board from one history and record its state in the other
// (returns whether the board was restored)
function restoreFrom(from, to) {
  if (!from.length) return false;
  stopStroke();
  const entry = from.pop();
  to.push({ action: entry.action, svg: svg.innerHTML });
  if (to.length > UNDO_BUFFER_SIZE) to.shift();
  svg.innerHTML = entry.svg;
  ctx.historyChanged();
  ctx.changed();
  return true;
}

export function undo() {
  return restoreFrom(undoHistory, redoHistory);
}

export function redo() {
  return restoreFrom(redoHistory, undoHistory);
}
