/*****************************************************************
 *
 *  A plugin for reveal.js to add slide annotations and a whiteboard.
 *
 *  Original version by Asvin Goel, goel@telematique.eu (based on v 0.6)
 *  Modified version by Mario Botsch, TU Dortmund
 *  Further contributions by Martin Heistermann, Bern University
 *
 *  License: MIT license
 *
 ******************************************************************/

// reference to Reveal object
let Reveal;

const STROKE_STEP_THRESHOLD = 2;

// polygon corners closer than this (board pixels) count as the same spot:
// no new corner, and the second click of a double-click
const SAME_SPOT_DISTANCE = 8;

// opacity of the fill of closed pen strokes (drawn with Alt)
const FILL_OPACITY = 0.25;

/************************************************************************
 ** Configuration options, global variables
 ************************************************************************/

// global config object from Reveal
let config;

// pen options
let penColors;
let penColor;
let penWidth;

// page dimensions
let pageHeight;
let pageWidth;

// Reveal HTML elements
let slides;
let slideZoom;

// different cursors used by whiteboard
let eraserCursor;
let eraserRadius = 10;
let laserCursor;
let penCursor;
let currentCursor;

// whether stroke is a laser-point-stroke
let isLaserStroke = false;

// laser strokes are drawn on their own layer over the whole viewport,
// such that they are not clipped at the slide boundary
let laserLayer = null;

// eraser with Alt: closed lasso, erases all strokes inside it
// ({ path on laser layer, board points, client points })
let lasso = null;

// Shift + pointer up keeps the stroke open as a polygon:
// { vertices (fixed corners), pressed (pointer down for the next corner) };
// finished by a pointer up without Shift, or by releasing Shift
let polygon = null;

// canvas for dynamic cursor generation
let cursorCanvas = document.createElement("canvas");
cursorCanvas.width = 20;
cursorCanvas.height = 20;

// store which tools are active
const NOTHING = 0;
const PEN = 1;
const ERASER = 2;
const LASER = 3;
const MOVE = 4;
let tool = PEN;

// variable used to block leaving HTML page
let unsavedAnnotations = false;
let autosave = true;

// save status shown on the save button
let saveFailed = false;

// whether to automatically turn on whiteboard when pencil hovers
let autoToggle = false;

// is the user generating a PDF?
const printMode = /print-pdf/gi.test(window.location.search);

// whiteboard canvas
let svg = null;
let stroke = null;
let points = null;
let eraserUndo = false;
let eraserPoint = null; // last eraser position while erasing

// geometry of finished strokes (bounding box, length), computed on demand
// for the eraser; strokes do not change once finished, and undo/redo
// creates new path elements, such that entries never get stale
const strokeGeometry = new WeakMap();

// global whiteboard status
let whiteboardActive = false;

// currently active fragment
let currentFragmentIndex = 0;

// here we save SVG snapshots for undo/redo
let undoHistory = [];
let redoHistory = [];
const undoBufferSize = 100;

// get configuration options from Reveal deck
function readConfig() {
  config = Reveal.getConfig().whiteboard || {};

  penColors = config.colors || [
    "var(--base07)",
    "var(--base06)",
    "var(--base05)",
    "var(--base04)",
    "var(--base03)",
    "var(--base02)",
    "var(--base01)",
    "var(--base00)",
    "var(--base08)",
    "var(--base09)",
    "var(--base0A)",
    "var(--base0B)",
    "var(--base0C)",
    "var(--base0D)",
    "var(--base0E)",
    "var(--base0F)"
  ];

  // reveal setting wrt slide dimension
  pageHeight = parseInt(Reveal.getConfig().height);
  pageWidth = parseInt(Reveal.getConfig().width);

  // reveal elements
  slides = document.querySelector(".reveal .slides");
  slideZoom = slides.style.zoom || 1;

  // autosave is on by default
  autosave = config.autosave ?? true;

  // autotoggle is off by default
  autoToggle = config.autotoggle ?? false;
}

/************************************************************************
 * Localization
 ************************************************************************/

const germanLocalization = {
  save_now: "Anmerkungen speichern",
  save_state: {
    saved: "alles gespeichert",
    unsaved: "ungespeicherte Änderungen",
    error: "Speichern fehlgeschlagen",
    unavailable: "Speichern hier nicht möglich"
  },
  toggle_grid: "Raster ein-/ausblenden",
  add_page: "Whiteboard Seite hinzufügen",
  pick_pen: "Stift auswählen",
  pen_settings: "Stifteinstellungen (Farbe & Größe)",
  pick_eraser: "Radierer auswählen",
  pick_laserpointer: "Laser-Pointer auswählen",
  toggle_whiteboard_mode: "Whiteboardmodus umschalten",
  undo: "Letzte Handlung rückgängig machen",
  redo: "Rückgängig gemachte Handlung wiederholen",
  paint_stroke: "Linie zeichnen",
  erase_stroke: "Linie radieren",
  clear_slide: "Folie leeren",
  clear_annotations: "Anmerkungen löschen",
  clear_dialog: {
    title: "Anmerkungen löschen?",
    note: "Das Löschen auf allen Folien lässt sich nicht rückgängig machen.",
    slide: "Diese Folie",
    all: "Alle Folien",
    cancel: "Abbrechen"
  },
  pick_color: "Farbe auswählen",
  pick_radius: "Radius auswählen",
  keybinds: {
    clear: "Whiteboard: Anmerkungen löschen",
    laserpointer: "Whiteboard: Laser-Pointer umschalten",
    eraser: "Whiteboard: Radierer umschalten",
    whiteboard: "Whiteboard: An-/Abschalten",
    color: "Whiteboard: Farbe ",
    radius2: "Whiteboard: Stiftgröße Radius 2",
    radius4: "Whiteboard: Stiftgröße Radius 4",
    radius6: "Whiteboard: Stiftgröße Radius 6"
  }
};

const englishLocalization = {
  save_now: "Save annotations",
  save_state: {
    saved: "all saved",
    unsaved: "unsaved changes",
    error: "saving failed",
    unavailable: "saving not possible here"
  },
  toggle_grid: "Toggle Grid",
  add_page: "Add Page",
  pick_pen: "Pick Pen",
  pen_settings: "Pen Settings (Color & Size)",
  pick_eraser: "Pick Eraser",
  pick_laserpointer: "Pick Laser Pointer",
  toggle_whiteboard_mode: "Toggle Whiteboard Mode",
  undo: "Undo last action",
  redo: "Redo last undone action",
  paint_stroke: "paint stroke",
  erase_stroke: "erase stroke",
  clear_slide: "clear slide",
  clear_annotations: "Delete annotations",
  clear_dialog: {
    title: "Delete annotations?",
    note: "Deleting on all slides cannot be undone.",
    slide: "This slide",
    all: "All slides",
    cancel: "Cancel"
  },
  pick_color: "Pick Color",
  pick_radius: "Pick Radius",
  keybinds: {
    clear: "Whiteboard: Delete annotations",
    laserpointer: "Whiteboard: Toggle laser pointer",
    eraser: "Whiteboard: Toggle eraser",
    whiteboard: "Whiteboard: De-/Activate",
    color: "Whiteboard: Color ",
    radius2: "Whiteboard: Pen radius 2",
    radius4: "Whiteboard: Pen radius 4",
    radius6: "Whiteboard: Pen radius 6"
  }
};

const lang = Decker.uiLanguage();
const l10n = lang === "de" ? germanLocalization : englishLocalization;

/************************************************************************
 * Setup GUI
 ************************************************************************/

let buttons;
let buttonWhiteboard;
let buttonSave;
let buttonGrid;
let buttonAdd;
let buttonUndo;
let buttonRedo;
let buttonPen;
let buttonEraser;
let buttonLaser;
let colorPicker;

function isPanelVisible() {
  return buttons.classList.contains("showMenu");
}

function hidePanel() {
  if (isPanelVisible()) {
    buttons.classList.remove("showMenu");
    hideColorPicker();
    document.removeEventListener("pointerdown", clickHidesPanel, true);
  }
}

function showPanel() {
  buttons.classList.add("showMenu");
  clearTimeout(autoToggleTimer);
  document.addEventListener("pointerdown", clickHidesPanel, true);
}

function clickHidesPanel(evt) {
  if (isPanelVisible() && !buttons.contains(evt.target)) {
    killEvent(evt);
    hidePanel();
  }
}

// function to generate a button
function createRadioButton(classes, callback, active = false, tooltip) {
  let b = document.createElement("button");
  b.className = "fa-button whiteboard " + classes;
  b.onclick = callback;
  b.ariaChecked = active;
  b.role = "radio";
  if (tooltip) b.title = tooltip;
  if (tooltip) b.setAttribute("aria-label", tooltip);
  buttons.appendChild(b);
  return b;
}

function createActionButton(classes, callback, tooltip) {
  let b = document.createElement("button");
  b.className = "fa-button whiteboard " + classes;
  b.onclick = callback;
  if (tooltip) b.title = tooltip;
  if (tooltip) b.setAttribute("aria-label", tooltip);
  buttons.appendChild(b);
  return b;
}

function createToggleButton(classes, callback, active = false, tooltip) {
  let b = document.createElement("button");
  b.className = "fa-button whiteboard " + classes;
  b.onclick = callback;
  b.ariaPressed = active;
  b.role = "switch";
  if (tooltip) b.title = tooltip;
  if (tooltip) b.setAttribute("aria-label", tooltip);
  buttons.appendChild(b);
  return b;
}

// separator between groups of buttons
function createSeparator() {
  let sep = document.createElement("div");
  sep.className = "whiteboard-separator";
  sep.setAttribute("role", "separator");
  buttons.appendChild(sep);
}

// setup all GUI elements
function createGUI() {
  buttons = document.createElement("div");
  buttons.id = "whiteboardButtons";
  buttons.classList.add("presenter-only");

  // groups from top to bottom: file, page, edit, tools, on/off
  // (the most used ones are closest to the on/off button)

  buttonSave = createActionButton(
    "fas fa-save",
    () => saveAnnotations(true),
    l10n.save_now
  );
  buttonSave.id = "whiteboardSaveButton";
  updateSaveButton();

  createSeparator();

  buttonGrid = createToggleButton(
    "fas fa-border-all checkbox",
    toggleGrid,
    false,
    l10n.toggle_grid
  );

  buttonAdd = createActionButton(
    "fas fa-plus",
    addWhiteboardPage,
    l10n.add_page
  );

  createSeparator();

  createActionButton(
    "fas fa-trash-can",
    openClearDialog,
    l10n.clear_annotations
  );

  buttonUndo = createActionButton("fas fa-undo", undo, l10n.undo);

  buttonRedo = createActionButton("fas fa-redo", redo, l10n.redo);

  createSeparator();

  buttonLaser = createRadioButton(
    "fas fa-circle-dot radiobutton",
    () => {
      if (!buttons.classList.contains("showMenu")) {
        showPanel();
        buttonLaser.focus();
        return;
      }
      selectTool(LASER);
    },
    false,
    l10n.pick_laserpointer
  );
  buttonLaser.id = "whiteboardLaserButton";

  buttonEraser = createRadioButton(
    "fas fa-eraser radiobutton",
    () => {
      if (!buttons.classList.contains("showMenu")) {
        showPanel();
        buttonEraser.focus();
        return;
      }
      selectTool(ERASER);
    },
    false,
    l10n.pick_eraser
  );

  // clicking the already selected pen toggles the pen settings popover
  // (via popovertarget), otherwise the popover toggle is cancelled
  buttonPen = createRadioButton(
    "fas fa-pen radiobutton",
    (evt) => {
      if (!buttons.classList.contains("showMenu")) {
        evt.preventDefault();
        showPanel();
        buttonPen.focus();
        return;
      }
      if (tool !== PEN) {
        evt.preventDefault();
        selectTool(PEN);
      }
    },
    false,
    l10n.pick_pen
  );
  buttonPen.setAttribute("popovertarget", "whiteboardColorPicker");
  buttonPen.id = "whiteboardPenButton";

  createSeparator();

  buttonWhiteboard = createActionButton(
    "fas fa-edit checkbox",
    toggleWhiteboard,
    l10n.toggle_whiteboard_mode
  );
  buttonWhiteboard.id = "whiteboardButton";

  if (Reveal.hasPlugin("ui-anchors")) {
    let anchors = Reveal.getPlugin("ui-anchors");
    anchors.placeButton(buttons, "BOTTOM_LEFT");
  }

  // generate color picker container
  colorPicker = document.createElement("div");
  colorPicker.id = "whiteboardColorPicker";
  colorPicker.setAttribute("popover", "auto");
  buttons.appendChild(colorPicker);

  // color buttons
  penColors.forEach((color) => {
    let b = document.createElement("button");
    b.className = "fa-button whiteboard fas fa-circle";
    b.onclick = (evt) => {
      selectPenColor(color);
      evt.stopImmediatePropagation();
    };
    b.dataset.color = color;
    b.setAttribute("role", "radio");
    b.setAttribute("aria-checked", String(color === penColor));
    b.title = l10n.pick_color;
    b.setAttribute("aria-label", l10n.pick_color);
    b.style.color = color;
    colorPicker.appendChild(b);
  });
  // pen radius buttons
  for (let r = 2; r < 17; r += 2) {
    const slideScale = Reveal.getScale();
    const radius = r * slideScale + "px";
    let b = document.createElement("button");
    b.className = "fa-button whiteboard fas fa-circle";
    b.style.fontSize = radius;
    b.onclick = (evt) => {
      selectPenRadius(r);
      evt.stopImmediatePropagation();
    };
    b.dataset.radius = r;
    b.setAttribute("role", "radio");
    b.setAttribute("aria-checked", String(r === penWidth));
    b.title = l10n.pick_radius + ": " + radius;
    b.setAttribute("aria-label", l10n.pick_radius + ": " + radius);
    colorPicker.appendChild(b);
  }
}

/* Set slides to full height, such that they contain the full-height whiteboard.
 * For centered slides, also enforce full height, and wrap the slide content
 * in a flex-box to achieve vertical centering. This is necessary, since
 * Reveal's slide centering leads to slides that do not have full height,
 * which in turn do not allow for a full-height whiteboard.
 */
function setupSlides() {
  Reveal.getSlides().forEach(function (slide) {
    slide.style.height = pageHeight + "px";

    if (Reveal.getConfig().center || slide.classList.contains("center")) {
      // Reveal implements centering by adjusting css:top. Remove this.
      slide.style.top = "";
      // Make sure centered slides have class center.
      slide.classList.add("center");
    }
  });
}

// create whiteboard SVG for current slide
// is currently called for each slide, even if we don't have strokes yet
function setupSVG(slide) {
  // get slide
  if (!slide) slide = Reveal.getCurrentSlide();
  if (!slide) return;

  // does SVG exist already?
  svg = slide.querySelector("svg.whiteboard");
  if (svg) return svg;

  // otherwise, let's create the SVG
  svg = document.createElementNS("http://www.w3.org/2000/svg", "svg");
  svg.classList.add("whiteboard");
  svg.setAttribute("data-prevent-swipe", "");
  svg.setAttribute("preserveAspectRatio", "none");
  svg.style.pointerEvents = "none";

  // SVG dimensions
  svg.style.width = "100%";
  svg.style.height = pageHeight + "px";

  // prevent accidental click, double-click, and context menu
  svg.oncontextmenu = killEvent;
  svg.onclick = killEvent;
  svg.ondblclick = (evt) => {
    closePolygon();
    return killEvent(evt);
  };

  // add SVG to slide
  slide.appendChild(svg);

  return svg;
}

/*
 * setup hidden SVG for defining grid pattern
 */
function createGridPattern() {
  let svg = document.createElementNS("http://www.w3.org/2000/svg", "svg");
  svg.style.position = "absolute";
  svg.style.left = "0px";
  svg.style.top = "0px";
  svg.style.width = "10px";
  svg.style.height = "10px";
  svg.style.pointerEvents = "none";
  const viewport = Reveal.getViewportElement();
  viewport.insertBefore(svg, viewport.firstChild);

  const h = Math.floor(Math.min(pageWidth, pageHeight) / 25);
  const rectWidth = pageWidth - 2;
  const rectHeight = pageHeight - 1;

  svg.innerHTML = `<defs>
      <pattern id="smallPattern" width="${h}" height="${h}" patternUnits="userSpaceOnUse">
          <path d="M ${h} 0 L 0 0 0 ${h}" fill="none" style="stroke:var(--base01); stroke-width:2px;"/>
      </pattern>
      <pattern id="gridPattern" width="${pageWidth}" height="${pageHeight}" patternUnits="userSpaceOnUse">
          <rect width="${rectWidth}" height="${rectHeight}" fill="url(#smallPattern)" style="stroke:var(--base02); stroke-width:3px;"/>
      </pattern>
  </defs>`;
}

/*
 * ignore this event, and don't propagate it further
 */
function killEvent(evt) {
  evt.preventDefault();
  evt.stopPropagation();
  return false;
}

/*****************************************************************
 * Internal GUI functions related to mouse cursor
 ******************************************************************/

function createLaserCursor() {
  cursorCanvas.width = 20;
  cursorCanvas.height = 20;
  let ctx = cursorCanvas.getContext("2d");

  // setup color gradient
  let col1 = "rgba(255, 100, 100, 1.0)";
  let col2 = "rgba(255, 0, 0, 0.9)";
  let col3 = "rgba(255, 0, 0, 0.7)";
  let col4 = "rgba(255, 0, 0, 0.0)";
  let grdLaser = ctx.createRadialGradient(10, 10, 1, 10, 10, 10);
  grdLaser.addColorStop(0.0, col1);
  grdLaser.addColorStop(0.3, col2);
  grdLaser.addColorStop(0.6, col3);
  grdLaser.addColorStop(1.0, col4);

  // render laser cursor
  ctx.clearRect(0, 0, 20, 20);
  ctx.fillStyle = grdLaser;
  ctx.fillRect(0, 0, 20, 20);
  laserCursor = "url(" + cursorCanvas.toDataURL() + ") 10 10, auto";
}

function createPenCursor() {
  let ctx = cursorCanvas.getContext("2d");

  // adjust canvas size and cursor radius using Reveal scale
  const slideScale = Reveal.getScale();
  const radius = Math.max(2, 0.5 * penWidth * slideScale);
  const width = radius * 2;
  cursorCanvas.width = width + 1;
  cursorCanvas.height = width + 1;

  // we cannot use penColor, since this might be contain a CSS variable
  // instead we have to evalute it
  let color = getComputedStyle(buttonPen).color;

  ctx.clearRect(0, 0, width, width);
  ctx.fillStyle = ctx.strokeStyle = color;
  ctx.lineWidth = 1;
  ctx.beginPath();
  ctx.arc(radius, radius, radius, 0, 2 * Math.PI);
  ctx.fill();

  penCursor =
    "url(" + cursorCanvas.toDataURL() + ") " + radius + " " + radius + ", auto";
}

function createEraserCursor() {
  let ctx = cursorCanvas.getContext("2d");

  // (adjust canvas size and eraser radius using Reveal scale)
  const slideScale = Reveal.getScale();
  // (integer size: canvas and cursor hotspot need whole pixels)
  const radius = Math.round(eraserRadius * slideScale);
  const width = 2 * radius;
  cursorCanvas.width = width;
  cursorCanvas.height = width;

  // filled, semi-transparent circle
  ctx.clearRect(0, 0, width, width);
  ctx.fillStyle = "rgba(255,255,255,0.7)";
  ctx.strokeStyle = "rgba(128, 128, 128, 0.8)";
  ctx.lineWidth = 2;
  ctx.beginPath();
  ctx.arc(radius, radius, radius - 2, 0, 2 * Math.PI);
  ctx.fill();
  ctx.stroke();
  eraserCursor =
    "url(" + cursorCanvas.toDataURL() + ") " + radius + " " + radius + ", auto";
}

// select a cursor
function selectCursor(cur) {
  currentCursor = cur;
}

// show currently selected cursor
function showCursor(cur) {
  if (cur != undefined) selectCursor(cur);
  slides.style.cursor = currentCursor;
}

// hide cursor
function hideCursor() {
  slides.style.cursor = "none";
}

// hide cursor after 1 sec
let hideCursorTimeout;
function triggerHideCursor() {
  clearTimeout(hideCursorTimeout);
  hideCursorTimeout = setTimeout(hideCursor, 1000);
}

/*****************************************************************
 * Internal GUI functions (not called by user)
 ******************************************************************/

/*
 * select active tool and update buttons & cursor
 */
function selectTool(newTool) {
  tool = newTool;

  // update tool icons, update cursor
  buttonLaser.setAttribute("aria-checked", "false");
  buttonEraser.setAttribute("aria-checked", "false");
  buttonPen.setAttribute("aria-checked", "false");

  // clicking the selected pen opens its settings -> adjust tooltip
  const penTooltip = tool === PEN ? l10n.pen_settings : l10n.pick_pen;
  buttonPen.title = penTooltip;
  buttonPen.setAttribute("aria-label", penTooltip);

  switch (tool) {
    case PEN:
      buttonPen.setAttribute("aria-checked", "true");
      buttonPen.style.color = penColor;
      selectCursor(penCursor);
      break;

    case ERASER:
      buttonEraser.setAttribute("aria-checked", "true");
      selectCursor(eraserCursor);
      break;

    case LASER:
      buttonLaser.setAttribute("aria-checked", "true");
      selectCursor(laserCursor);
      break;
  }

  hideColorPicker();
}

/*
 * switch between laser and pen
 */
function toggleLaser() {
  if (tool == LASER) selectTool(PEN);
  else selectTool(LASER);
}

/*
 * switch between eraser and pen
 */
function toggleEraser() {
  if (tool == ERASER) selectTool(PEN);
  else selectTool(ERASER);
}

function hideColorPicker() {
  if (colorPicker.matches(":popover-open")) colorPicker.hidePopover();
}

function selectPenColor(col) {
  penColor = col;
  colorPicker.querySelectorAll("[data-color]").forEach((button) => {
    const selected = button.dataset.color === col;
    button.setAttribute("aria-checked", String(selected));
    button.tabIndex = selected ? 0 : -1;
  });
  buttonPen.style.color = penColor;
  createPenCursor();
  usePen();
}

function selectPenRadius(radius) {
  penWidth = radius;
  colorPicker.querySelectorAll("[data-radius]").forEach((button) => {
    const selected = Number(button.dataset.radius) === radius;
    button.setAttribute("aria-checked", String(selected));
    button.tabIndex = selected ? 0 : -1;
  });
  createPenCursor();
  usePen();
}

// after changing color or width: switch to the pen, or update its cursor
// (selectTool would close the pen settings, so only call it when needed)
function usePen() {
  if (tool !== PEN) selectTool(PEN);
  else selectCursor(penCursor);
}

function enableWhiteboard() {
  // do only prevent activation of whiteboard mode - deactivation should always be possible
  if (!Decker?.isPresenterMode?.()) return;

  whiteboardActive = true;
  clearTimeout(autoToggleTimer);

  // show scrollbar
  slides.classList.add("whiteboard-active");

  // show buttons, whiteboard button now closes the whiteboard
  buttons.classList.add("active");
  buttonWhiteboard.classList.replace("fa-edit", "fa-xmark");

  // activate SVG
  if (svg) {
    svg.style.pointerEvents = "auto";
  }
}

function disableWhiteboard() {
  stopStroke();
  whiteboardActive = false;
  clearTimeout(autoToggleTimer);

  // hide scrollbar
  slides.classList.remove("whiteboard-active");

  // hide buttons, whiteboard button now opens the whiteboard
  buttons.classList.remove("active");
  buttonWhiteboard.classList.replace("fa-xmark", "fa-edit");
  hideColorPicker();

  // reset SVG
  if (svg) {
    svg.style.pointerEvents = "none";
  }

  // reset cursor
  clearTimeout(hideCursorTimeout);
  slides.style.cursor = "";
}

function toggleWhiteboard(state) {
  const activate = typeof state === "boolean" ? state : !whiteboardActive;
  if (activate) {
    enableWhiteboard();
  } else {
    disableWhiteboard();
  }
}

let autoToggleTimer;
function autoToggleOff(evt) {
  if (evt.pointerType == "pen") {
    // an open polygon waits for further corners (the pen hovers in between)
    if (polygon) return;
    if (
      whiteboardActive &&
      evt.target.classList.contains("whiteboard") &&
      !isPanelVisible()
    ) {
      clearTimeout(autoToggleTimer);
      autoToggleTimer = setTimeout(disableWhiteboard, 2000);
    }
  }
}
function autoToggleOn(evt) {
  if (evt.pointerType == "pen") {
    clearTimeout(autoToggleTimer);
    if (!whiteboardActive) {
      enableWhiteboard();
    }
  }
}

// set unsavedAnnotations and update save icon
function needToSave(b) {
  unsavedAnnotations = b;
  updateSaveButton();
}

// can annotations be saved at all (not in electron, only for decks)?
function canSave() {
  return !window.Decker.isElectron() && !!annotationURL();
}

// show save status (saved, unsaved, error) on the save button
function updateSaveButton() {
  if (!buttonSave) return;
  const state = !canSave()
    ? "unavailable"
    : saveFailed
      ? "error"
      : unsavedAnnotations
        ? "unsaved"
        : "saved";
  buttonSave.dataset.state = state;
  buttonSave.ariaDisabled = state === "unavailable" ? "true" : "false";
  const label = l10n.save_now + " (" + l10n.save_state[state] + ")";
  buttonSave.title = label;
  buttonSave.setAttribute("aria-label", label);
}

/*
 * add one page to whiteboard (only when drawing on back-board!)
 */
function addWhiteboardPage() {
  if (!svg) return;
  let boardHeight = svg.clientHeight;
  setWhiteboardHeight(boardHeight + pageHeight);
  slides.classList.add("animateScroll");
  slides.scrollTop = boardHeight;
}

function adjustWhiteboardHeight() {
  // hide grid, so that height computation only depends on strokes
  let rect = getGridRect();
  let display;
  if (rect) {
    display = rect.style.display;
    rect.style.display = "none";
  }

  // both SVG and slide (its parent) have to be visible
  // for the following svg.getBBox() to work.
  const slide = svg.parentElement;
  const slideDisplay = slide.style.display;
  const svgDisplay = svg.style.display;
  svg.style.display = "block";
  slide.style.display = "block";

  // get height of current annotations (w/o grid).
  const bbox = svg.getBBox();
  const scribbleHeight = bbox.y + bbox.height;

  // restore previous visibility
  if (rect) rect.style.display = display;
  svg.style.display = svgDisplay;
  slide.style.display = slideDisplay;

  // rounding
  var height = pageHeight * Math.max(1, Math.ceil(scribbleHeight / pageHeight));
  setWhiteboardHeight(height);
}

function setWhiteboardHeight(svgHeight) {
  const needScrollbar = svgHeight > pageHeight;

  // set height of SVG
  svg.style.height = svgHeight + "px";

  // if grid exists, adjust its height
  let rect = getGridRect();
  if (rect) rect.setAttribute("height", svgHeight - pageHeight);

  // update scrollbar of slides container
  if (needScrollbar) {
    slides.classList.add("needScrollbar");
  } else {
    slides.classList.remove("needScrollbar");
  }

  // adjust with of slides container to accomodate scrollbar
  let currentWidth = slides.clientWidth;
  if (currentWidth != pageWidth) {
    const width = 2 * pageWidth - currentWidth;
    slides.style.width = width + "px";
  }

  // activate/deactivate pulsing border indicator
  if (needScrollbar) {
    if (!printMode) {
      // (re-)start border pulsing
      // (taken from https://css-tricks.com/restart-css-animation/)
      slides.classList.remove("pulseBorder");
      void slides.offsetWidth; // this does the magic!
      slides.classList.add("pulseBorder");
    }
  } else {
    slides.classList.remove("pulseBorder");
  }

  updateGridButton();
}

/*****************************************************************
 * Public GUI functions that can be triggered by user
 ******************************************************************/

/*
 * User wants to delete annotations (trash button or key Delete):
 * ask whether on this slide or on all slides
 */
async function openClearDialog() {
  if (!whiteboardActive || !svg) return;
  stopStroke();
  // the panel's click handler would swallow clicks into the dialog
  hidePanel();

  const note = document.createElement("p");
  note.textContent = l10n.clear_dialog.note;

  // Enter picks the first option, Escape the last one
  const choice = await window.showDialog(
    l10n.clear_dialog.title,
    note,
    [
      { text: l10n.clear_dialog.slide, value: "SLIDE" },
      { text: l10n.clear_dialog.all, value: "ALL" },
      { text: l10n.clear_dialog.cancel, value: "CANCEL" }
    ],
    "warning"
  );
  if (choice.submit === "SLIDE") clearSlide();
  else if (choice.submit === "ALL") clearAllSlides();
}

/*
 * delete annotations on current slide (can be undone)
 */
function clearSlide() {
  if (!svg) return;
  stopStroke();
  let strokes = svg.querySelectorAll("svg>path");
  let grid = getGridRect();
  if (strokes.length || grid) {
    pushUndoHistory(l10n.clear_slide);
  }
  if (strokes.length) {
    strokes.forEach((stroke) => {
      stroke.remove();
    });
    needToSave(true);
  }

  if (grid) {
    grid.remove();
    needToSave(true);
  }

  setWhiteboardHeight(pageHeight);
}

/*
 * delete annotations on all slides (cannot be undone,
 * the undo history only covers the current slide)
 */
function clearAllSlides() {
  stopStroke();
  let removed = false;
  slides.querySelectorAll("svg.whiteboard").forEach((board) => {
    board.querySelectorAll(":scope > path, :scope > rect").forEach((el) => {
      el.remove();
      removed = true;
    });
  });
  clearUndoHistory();
  if (svg) setWhiteboardHeight(pageHeight);
  if (removed) needToSave(true);
}

/*
 * create the layer for laser strokes (fixed, covers the whole viewport)
 */
function createLaserLayer() {
  laserLayer = document.createElementNS("http://www.w3.org/2000/svg", "svg");
  laserLayer.id = "whiteboardLaserLayer";
  Reveal.getViewportElement().appendChild(laserLayer);
}

/*
 * Remove all laser strokes
 */
function clearLaserStrokes() {
  laserLayer?.replaceChildren();
}

/*
 * put a path on the laser layer, with a width that scales like the slide
 */
function makeLaserStroke(path) {
  path.classList.add("laser");
  path.style.strokeWidth = 3 * Reveal.getScale() + "px";
  laserLayer.appendChild(path);
}

/*
 * keep events of a stroke (pen, laser, eraser) coming to the board,
 * also when the pointer leaves it
 */
function capturePointer(evt) {
  try {
    svg.setPointerCapture(evt.pointerId);
  } catch (e) {
    // pointer is not active anymore
  }
}

/*
 * stroke coordinates of a pointer event:
 * laser in client coordinates, pen in board coordinates clamped to the board
 * (the captured pointer may leave the board, but pen strokes must not:
 * they would be invisible, and points below the board would add pages)
 */
function eventPoint(evt) {
  if (isLaserStroke) return [evt.clientX, evt.clientY];
  const boardHeight = parseFloat(svg.style.height) || pageHeight;
  return [
    clamp(evt.offsetX / slideZoom, 0, pageWidth),
    clamp(evt.offsetY / slideZoom, 0, boardHeight)
  ];
}

function clamp(value, min, max) {
  return Math.min(Math.max(value, min), max);
}

/*
 * return grid rect
 */
function getGridRect() {
  if (svg) return svg.querySelector("svg>rect");
}

/*
 * grid button: pressed if the slide has a grid, disabled if there is
 * neither an extra page (the grid only covers extra pages) nor a grid
 */
function updateGridButton() {
  const hasGrid = !!svg && !!getGridRect();
  const hasExtraPage = !!svg && parseFloat(svg.style.height) > pageHeight;
  buttonGrid.ariaPressed = String(hasGrid);
  buttonGrid.ariaDisabled = String(!hasGrid && !hasExtraPage);
}

/*
 * add/remove background rectangle with grid pattern
 */
function toggleGrid() {
  if (!svg || buttonGrid.ariaDisabled === "true") return;

  // if grid exists, remove it
  let rect = getGridRect();
  if (rect) {
    rect.remove();
  }

  // otherwise, add it
  else {
    const boardHeight = svg.clientHeight;

    // add large rect with this pattern
    let rect = document.createElementNS("http://www.w3.org/2000/svg", "rect");
    svg.insertBefore(rect, svg.firstChild);

    rect.setAttribute("x", 0);
    rect.setAttribute("y", pageHeight);
    rect.setAttribute("width", "100%");
    rect.setAttribute("height", Math.max(0, boardHeight - pageHeight));

    rect.style.fill = "url(#gridPattern)";
    rect.style.stroke = "none";
    rect.style.pointerEvents = "none";
  }

  updateGridButton();

  needToSave(true);
}

/*****************************************************************
 ** Undo and re-do
 ******************************************************************/

// undo and redo entries: { action, svg },
// undo: SVG before the action, redo: SVG after it

function updateUndoButtons() {
  const lastUndo = undoHistory[undoHistory.length - 1];
  buttonUndo.ariaDisabled = String(!lastUndo);
  buttonUndo.title = lastUndo ? l10n.undo + ": " + lastUndo.action : l10n.undo;
  buttonUndo.setAttribute("aria-label", buttonUndo.title);

  const lastRedo = redoHistory[redoHistory.length - 1];
  buttonRedo.ariaDisabled = String(!lastRedo);
  buttonRedo.title = lastRedo ? l10n.redo + ": " + lastRedo.action : l10n.redo;
  buttonRedo.setAttribute("aria-label", buttonRedo.title);
}

function clearUndoHistory() {
  undoHistory = [];
  redoHistory = [];
  updateUndoButtons();
}

// snapshot the board before a new action (which invalidates redo)
function pushUndoHistory(action) {
  undoHistory.push({ action: action, svg: svg.innerHTML });
  if (undoHistory.length > undoBufferSize) undoHistory.shift();
  redoHistory = [];
  updateUndoButtons();
}

// restore the board from one history and record its state in the other
function restoreFrom(from, to) {
  if (!from.length) return;
  stopStroke();
  const entry = from.pop();
  to.push({ action: entry.action, svg: svg.innerHTML });
  if (to.length > undoBufferSize) to.shift();
  svg.innerHTML = entry.svg;
  adjustWhiteboardHeight();
  updateUndoButtons();
  needToSave(true);
}

function undo() {
  restoreFrom(undoHistory, redoHistory);
}

function redo() {
  restoreFrom(redoHistory, undoHistory);
}

/*****************************************************************
 ** Load and save
 ******************************************************************/

/*
 * load scribbles from default URL
 * use Promise to ensure loading in init()
 */
async function loadAnnotations() {
  const filename = annotationURL();
  if (!filename) return;
  let response;
  try {
    response = await fetch(filename);
  } catch (err) {
    console.warn("Cannot load " + filename + ": " + err);
    return;
  }

  // Annotation files are optional; HTTP errors must not block initialization.
  if (!response.ok) return;

  try {
    const storage = await response.json();

    // create SVGs
    if (storage.whiteboardVersion && storage.whiteboardVersion >= 2) {
      storage.annotations.forEach((page) => {
        let slide = document.getElementById(page.slide);
        if (slide) {
          // use global SVG
          svg = setupSVG(slide);
          if (svg) {
            svg.innerHTML = page.svg;
            svg.style.display = "none";
          }
        }
      });
    } else {
      console.warn("Old whiteboard annotations are not supported anymore");
      return;
    }

    // adjust height for PDF export
    if (printMode) {
      slides.querySelectorAll("svg.whiteboard").forEach((mysvg) => {
        svg = mysvg;
        svg.style.display = "block";
        adjustWhiteboardHeight();
      });
    }
  } catch (err) {
    console.error("Cannot parse " + filename + ": " + err);
  }
}

/*
 * URL for loading/saving annotations: foo-deck.html -> foo-annot.json
 * (null if the page is not a *-deck.html)
 */
function annotationURL() {
  const url = new URL(location.href);
  if (!/-deck\.html$/.test(url.pathname)) return null;
  url.search = "";
  url.hash = "";
  url.pathname = url.pathname.replace(/-deck\.html$/, "-annot.json");
  return url.href;
}

/*
 * filename for downloading annotations (last segment of annotationURL)
 */
function annotationFilename(url) {
  const path = new URL(url).pathname;
  return decodeURIComponent(path.split("/").pop());
}

/*
 * return annotations as Blob
 */
function annotationBlob() {
  let storage = { whiteboardVersion: 3.0, annotations: [] };

  slides.querySelectorAll("svg.whiteboard").forEach((svg) => {
    if (svg.children.length) {
      storage.annotations.push({
        slide: svg.parentElement.id,
        svg: svg.innerHTML
      });
    }
  });

  return new Blob([JSON.stringify(storage)], {
    type: "application/json"
  });
}

/*
 * save annotations to decker server
 * (force: save even if there are no unsaved changes)
 */
async function saveAnnotations(force = false) {
  if (!unsavedAnnotations && !force) return;

  // cannot save annotations in electron app,
  // and there is no annotation file for non-deck pages
  if (!canSave()) return;
  const url = annotationURL();

  // snapshot annotations now, such that strokes drawn while saving
  // keep the unsaved flag
  const blob = annotationBlob();
  saveFailed = false;
  needToSave(false);

  // also save to downloads folder (just to be save(r))
  let a = document.createElement("a");
  a.classList.add("whiteboard"); // otherwise a.click() is prevented/cancelled by global listener
  document.body.appendChild(a);
  try {
    a.download = annotationFilename(url);
    a.href = window.URL.createObjectURL(blob);
    a.click();
    const href = a.href;
    setTimeout(() => window.URL.revokeObjectURL(href), 0);
  } catch (error) {
    console.error("whiteboard annotations could not be downloaded: " + error);
  }
  document.body.removeChild(a);

  // save to decker server
  // (keepalive lets the request survive page unload, but browsers reject
  // keepalive requests with bodies above 64 KiB, so use it only below that)
  try {
    const response = await fetch(url, {
      method: "PUT",
      body: blob,
      keepalive: blob.size < 64 * 1024
    });
    if (response.ok) {
      console.log("whiteboard annotations saved to deck directory");
    } else {
      saveFailed = true;
      needToSave(true);
      console.warn(
        "whiteboard annotations could not be saved to decker: HTTP " +
          response.status
      );
    }
  } catch (error) {
    saveFailed = true;
    needToSave(true);
    console.warn(
      "whiteboard annotations could not be saved to decker: " + error
    );
  }
}

/*****************************************************************
 ** Geometry helper functions
 ******************************************************************/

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

// return string representation of point p (two decimal digits)
function printPoint(p) {
  return p[0].toFixed(1) + " " + p[1].toFixed(1);
}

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
function isStrokeErased(path, a, b) {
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

/*****************************************************************
 * GUI methods to start, continue, and stop a stroke
 * Are called from pointer/mouse callback
 * Call low-level drawing routines
 ******************************************************************/

/*
 * show the board's border while a pen stroke is close to it
 * (point in board coordinates, clamped to the board)
 */
function updateEdgeHint(point) {
  const boardHeight = parseFloat(svg.style.height) || pageHeight;
  const [x, y] = point;
  const hint_distance = pageWidth * 0.1;
  const near =
    x < hint_distance ||
    y < hint_distance ||
    x > pageWidth - hint_distance ||
    y > boardHeight - hint_distance;
  svg.classList.toggle("near-edge", near);
}

function hideEdgeHint() {
  svg?.classList.remove("near-edge");
}

/*
 * start a stroke:
 * compute mouse position, setup new stroke
 */
function startStroke(evt) {
  // don't start stroke if one is still active
  if (stroke) return;

  const point = eventPoint(evt);

  // add stroke to laser layer or to SVG
  stroke = document.createElementNS("http://www.w3.org/2000/svg", "path");
  capturePointer(evt);
  if (isLaserStroke) {
    makeLaserStroke(stroke);
  } else {
    // Snapshot the board before inserting the new stroke.
    pushUndoHistory(l10n.paint_stroke);
    svg.appendChild(stroke);
    stroke.style.stroke = penColor;
    stroke.style.strokeWidth = penWidth + "px";

    // add fragment index to stroke
    if (currentFragmentIndex != undefined) {
      stroke.setAttribute("data-frag", currentFragmentIndex);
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
 * append mouse point to active stroke
 */
function continueStroke(evt) {
  // we need an active stroke
  if (!stroke) return;

  // collect coalesced events
  let events = [evt];
  if (evt.getCoalescedEvents) {
    const coalescedEvents = evt.getCoalescedEvents();
    if (coalescedEvents?.length) events = coalescedEvents;
  }

  // process events
  for (let evt of events) {
    if (evt.buttons > 0) {
      const newPoint = eventPoint(evt);
      const oldPoint = points[points.length - 1];

      // only do something if mouse position changed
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
 * stop current stroke:
 */
function stopStroke(evt) {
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
      needToSave(true);
    }
  }

  // Always reset drawing state, including on interrupted input.
  stroke = null;
  points = null;
  isLaserStroke = false;
  eraserUndo = false;
  eraserPoint = null;
  polygon = null;
  hideEdgeHint();
  cancelLasso();
}

/*
 * polygon (Shift + pointer up): corners, optionally followed by
 * the current pointer position; every point is doubled, such that
 * each quadratic Bezier segment of renderStroke has its control point
 * at one of its ends, i.e., is a straight line (sharp corners)
 */
function polygonPoints(current) {
  const pts = polygon.vertices.flatMap((v) => [v, v]);
  if (current) pts.push(current, current);
  return pts;
}

// pointer up with Shift: add a corner, keep the stroke open
function addPolygonVertex(evt) {
  if (!polygon) {
    polygon = { vertices: [points[0]], pressed: false, lastAdded: false };
  }
  polygon.pressed = false;
  const point = eventPoint(evt);
  const last = polygon.vertices[polygon.vertices.length - 1];
  polygon.lastAdded = distance(point, last) > SAME_SPOT_DISTANCE;
  if (polygon.lastAdded) polygon.vertices.push(point);
  points = polygonPoints();
  setFilled(stroke, evt.altKey);
  renderStroke(points, stroke);
}

// pointer moves (hovering or pressed): line from last corner to pointer
function movePolygon(evt) {
  const point = eventPoint(evt);
  points = polygonPoints(point);
  setFilled(stroke, evt.altKey);
  renderStroke(points, stroke);
  if (!isLaserStroke) updateEdgeHint(point);
}

// Shift released (or window lost focus) between corners
function finishPolygon() {
  if (polygon && !polygon.pressed) stopStroke();
}

// double-click: close the polygon (first corner as last one) and finish it;
// only if its second click hit the same spot, i.e., did not add a corner
// (the browser also reports two quick clicks at different corners as
// double-click, in particular for a stylus)
function closePolygon() {
  if (!polygon || polygon.pressed || polygon.lastAdded) return;
  polygon.vertices.push(polygon.vertices[0]);
  stopStroke();
}

/*
 * eraser lasso (Alt): collect points of a closed curve,
 * on release erase all strokes that lie completely inside
 */
function startLasso(evt) {
  capturePointer(evt);
  const path = document.createElementNS("http://www.w3.org/2000/svg", "path");
  path.classList.add("lasso");
  laserLayer.appendChild(path);
  lasso = { path: path, board: [], client: [] };
  extendLasso(evt);
}

function extendLasso(evt) {
  let events = [evt];
  if (evt.getCoalescedEvents) {
    const coalescedEvents = evt.getCoalescedEvents();
    if (coalescedEvents?.length) events = coalescedEvents;
  }
  for (const e of events) {
    lasso.board.push(eventPoint(e));
    lasso.client.push([e.clientX, e.clientY]);
  }
  const d = lasso.client.map(printPoint).join(" L ");
  lasso.path.setAttribute("d", "M " + d + " Z");
}

function finishLasso() {
  const polygon = lasso.board;
  cancelLasso();
  if (polygon.length < 3) return;

  let erased = false;
  svg.querySelectorAll("path").forEach((stroke) => {
    if (isStrokeInPolygon(stroke, polygon)) {
      if (!erased) {
        pushUndoHistory(l10n.erase_stroke);
        erased = true;
      }
      stroke.remove();
    }
  });
  if (erased) needToSave(true);
}

function cancelLasso() {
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
 * erase a stroke:
 * compute mouse position, compute "collision" with each stroke
 */
function eraseStroke(evt) {
  // all eraser positions since the last event (coalesced events),
  // each erasing along the way from the previous one, such that
  // fast swipes do not skip strokes
  let events = evt.getCoalescedEvents?.() ?? [];
  if (!events.length) events = [evt];

  for (const e of events) {
    const point = [e.offsetX / slideZoom, e.offsetY / slideZoom];
    const from = eraserPoint ?? point;
    eraserPoint = point;

    svg.querySelectorAll("path").forEach((stroke) => {
      if (isStrokeErased(stroke, from, point)) {
        if (!eraserUndo) {
          pushUndoHistory(l10n.erase_stroke);
          eraserUndo = true;
        }
        stroke.remove();
        needToSave(true);
      }
    });
  }
}

/*****************************************************************
 * pointer and mouse callbacks
 ******************************************************************/

function pointerMode(evt) {
  // target has to be SVG
  if (evt.target != svg) return NOTHING;
  return inputMode(evt);
}

/*
 * mode from tool, pointer type, and pressed buttons (wherever the pointer is)
 */
function inputMode(evt) {
  // no buttons -> mouse move
  if (!evt.buttons) return MOVE;

  switch (evt.pointerType) {
    case "pen": {
      // eraser selected && pen on wacom (button 1) -> eraser
      if (tool == ERASER && evt.buttons == 1) return ERASER;
      // eraser tip on wacom -> eraser
      if (evt.buttons >= 4) return ERASER;
      // laser selected && pen on wacom (button 1) -> laser
      if (tool == LASER && evt.buttons == 1) return LASER;
      // pen selected && pen on wacom (button 1) && button 2 -> laser
      if (tool == PEN && evt.buttons == 3) return LASER;
      // pen selected && pen on wacom (button 1) -> pen
      if (tool == PEN && evt.buttons == 1) return PEN;
      break;
    }
    case "mouse": {
      // eraser selected && left mouse -> eraser
      if (tool == ERASER && evt.buttons == 1) return ERASER;
      // pen selected && middle mouse -> eraser
      if (tool == PEN && evt.buttons == 4) return ERASER;
      // laser selected && left mouse -> laser
      if (tool == LASER && evt.buttons == 1) return LASER;
      // pen selected && right mouse -> laser
      if (tool == PEN && evt.buttons == 2) return LASER;
      // pen selected && left mouse -> pen
      if (tool == PEN && evt.buttons == 1) return PEN;
      break;
    }
  }
  return NOTHING;
}

function pointerdown(evt) {
  // only when whiteboard is active
  if (!whiteboardActive) return;

  // open polygon: pressing starts the next corner
  if (polygon) {
    polygon.pressed = true;
    capturePointer(evt);
    return killEvent(evt);
  }

  switch (pointerMode(evt)) {
    case ERASER:
      if (evt.pointerType == "pen") {
        clearTimeout(hideCursorTimeout);
        hideCursor();
      } else {
        clearTimeout(hideCursorTimeout);
        showCursor(eraserCursor);
      }
      eraserUndo = false;
      eraserPoint = null;
      if (evt.altKey) startLasso(evt);
      else {
        capturePointer(evt);
        eraseStroke(evt);
      }
      return killEvent(evt);

    case LASER:
      clearTimeout(hideCursorTimeout);
      hideCursor();
      isLaserStroke = true;
      startStroke(evt);
      return killEvent(evt);

    case PEN:
      clearTimeout(hideCursorTimeout);
      hideCursor();
      startStroke(evt);
      return killEvent(evt);
  }
}

/*
 * laser strokes may also start outside the slide, on the empty area
 * around it (Reveal element or slide backgrounds, not on UI elements);
 * the pointer is then captured by the board, whose listeners continue the stroke
 */
function marginPointer(evt) {
  if (!whiteboardActive || !svg || stroke) return;
  const reveal = Reveal.getRevealElement();
  if (evt.target !== reveal && !evt.target.closest(".backgrounds")) return;
  if (inputMode(evt) !== LASER) return;
  isLaserStroke = true;
  startStroke(evt);
  // without capture, the board would never see this stroke's events
  if (!svg.hasPointerCapture(evt.pointerId)) stopStroke();
  return killEvent(evt);
}

/*
 * has the stylus tip or the mouse button been lifted?
 * (a stylus with its button pressed sends no pointerup when the tip is lifted)
 */
function contactLost(evt) {
  return evt.pointerType == "pen" ? !(evt.buttons & 1) : !evt.buttons;
}

function pointermove(evt) {
  // only when whiteboard is active
  if (!whiteboardActive) return;

  // open polygon: line from the last corner follows the pointer,
  // also while hovering
  if (polygon) {
    if (evt.target != svg) return;
    if (evt.pointerType == "mouse") {
      showCursor();
      triggerHideCursor();
    } else {
      hideCursor();
    }
    movePolygon(evt);
    return killEvent(evt);
  }

  // eraser lasso: until the stylus (tip or eraser end) or mouse is lifted
  if (lasso) {
    if (evt.target != svg) return;
    if (!evt.buttons) return pointerup(evt);
    extendLasso(evt);
    return killEvent(evt);
  }

  // an active stroke keeps its mode (pen or laser) until contact is lost,
  // whatever buttons are pressed or released in between
  if (stroke) {
    if (evt.target != svg) return;
    if (contactLost(evt)) return pointerup(evt);
    continueStroke(evt);
    return killEvent(evt);
  }

  const mode = pointerMode(evt);
  switch (mode) {
    case MOVE:
      // hovering: the next eraser contact starts a new swipe
      eraserPoint = null;
      if (evt.pointerType == "pen") {
        clearTimeout(hideCursorTimeout);
        hideCursor();
      } else {
        showCursor();
        triggerHideCursor();
      }
      return;

    case ERASER:
      if (evt.altKey) startLasso(evt);
      else {
        capturePointer(evt);
        eraseStroke(evt);
      }
      return killEvent(evt);

    case LASER:
      // stylus button pressed while hovering (pointerdown with button 2 only),
      // then the tip touches down: no additional pointerdown
      isLaserStroke = true;
      startStroke(evt);
      return killEvent(evt);

    case PEN:
      // strokes only start on pointerdown
      hideCursor();
      return killEvent(evt);
  }
}

function pointerup(evt) {
  // only when whiteboard is active
  if (!whiteboardActive) return;
  // event has to happen for SVG
  if (evt.target != svg) return;
  // only pen and mouse events
  if (evt.pointerType != "pen" && evt.pointerType != "mouse") return;

  // open polygon: only a real pointer up adds a corner or finishes it
  // (not pointerout while hovering, not lostpointercapture after pointerup)
  if (polygon && evt.type != "pointerup") {
    if (evt.type == "pointercancel") stopStroke();
    return;
  }

  // Shift: add corner to polygon, otherwise finish eraser lasso or stroke
  if (stroke && evt.type == "pointerup" && evt.shiftKey) {
    addPolygonVertex(evt);
  } else {
    if (lasso) finishLasso();
    stopStroke(evt);
  }

  // select cursor based on tool (NOT pointerMode!)
  switch (tool) {
    case PEN:
      selectCursor(penCursor);
      break;

    case LASER:
      selectCursor(laserCursor);
      break;

    case ERASER:
      selectCursor(eraserCursor);
      break;
  }

  // re-activate cursor hiding
  triggerHideCursor();

  // don't propagate event any further
  if (evt.cancelable) evt.preventDefault();
  evt.stopPropagation();
  return false;
}

/*****************************************************************
 * Setup event listeners
 ******************************************************************/

// when drawing, prevent touch events triggering clicks
// (e.g. menu icon, control arrows)
// only allow clicks for our (.whiteboard) buttons and for dialogs
function preventTouchClick(evt) {
  if (
    whiteboardActive &&
    !evt.target.classList.contains("whiteboard") &&
    !evt.target.closest("dialog")
  ) {
    return killEvent(evt);
  }
}

// handle fragments
function fragmentChanged() {
  // hide pen dialog
  hideColorPicker();

  // determine current fragment index
  currentFragmentIndex = Reveal.getIndices().f;

  if (svg && currentFragmentIndex != undefined) {
    // adjust fragment visibility
    svg.querySelectorAll("svg>path[data-frag]").forEach((stroke) => {
      stroke.style.visibility =
        stroke.getAttribute("data-frag") > currentFragmentIndex &&
        stroke.getBBox().y < pageHeight
          ? "hidden"
          : "visible";
    });
  }
}

// prevent iPad pen to trigger scrolling (by killing touchstart
// whenever force is detected
function preventPenScroll(evt) {
  if (whiteboardActive && evt.targetTouches[0].force) {
    return killEvent(evt);
  }
}

// what to do when the slide changes
function slideChanged(evt) {
  stopStroke();

  if (!printMode) {
    // hide pen dialog
    hideColorPicker();

    // determine current fragment index
    currentFragmentIndex = Reveal.getIndices().f;

    // hide all SVG's
    slides.querySelectorAll("svg.whiteboard").forEach((svg) => {
      svg.style.display = "none";
    });

    // clear laser strokes of previous slide
    clearLaserStrokes();

    // setup and show current slide's SVG (adjust slide height before!)
    setupSVG();
    svg.style.display = "block";

    // activate/deactivate SVG
    toggleWhiteboard(whiteboardActive);

    // set height based on annotations
    adjustWhiteboardHeight();

    // setup slides container
    slides.classList.remove("animateScroll");
    slides.scrollTop = 0;

    // adjust fragment visibility
    fragmentChanged();

    // update SVG grid icon
    updateGridButton();

    // clear undo history (updates icon)
    clearUndoHistory();

    // just to be sure, update slide zoom
    slideZoom = slides.style.zoom || 1;
  }
}

// register all event listeners to window and Reveal deck
function setupCallbacks() {
  // setup pointer events
  slides.addEventListener("pointerdown", pointerdown, true);
  slides.addEventListener("pointermove", pointermove);

  // start laser strokes outside the slide
  Reveal.getRevealElement().addEventListener("pointerdown", marginPointer);
  Reveal.getRevealElement().addEventListener("pointermove", marginPointer);
  slides.addEventListener("pointerup", pointerup);
  slides.addEventListener("pointerout", pointerup);
  slides.addEventListener("pointercancel", pointerup);
  slides.addEventListener("lostpointercapture", pointerup);

  // autotoggle: turn on at pen-hover, turn off when stroke it stopped or pointer is lost
  if (autoToggle) {
    slides.addEventListener("pointerover", autoToggleOn);
    slides.addEventListener("pointerup", autoToggleOff);
    slides.addEventListener("pointerout", autoToggleOff);
  }

  // Intercept page leave when data is not saved
  window.addEventListener("beforeunload", function (evt) {
    if (unsavedAnnotations) {
      if (autosave) {
        console.log("whiteboard: auto-saving annotations");
        saveAnnotations();
      } else {
        evt.preventDefault();
        evt.returnValue = "You have unsaved annotations";
        return evt.returnValue;
      }
    }
  });

  // when drawing, stop ANY context menu from being opened
  window.addEventListener(
    "contextmenu",
    function (evt) {
      if (whiteboardActive) {
        return killEvent(evt);
      }
    },
    true
  );

  window.addEventListener("touchstart", preventTouchClick, true);
  window.addEventListener("touchend", preventTouchClick, true);
  slides.addEventListener("touchstart", preventPenScroll);

  // Alt draws filled strokes: keep the browser (Windows, Linux)
  // from focusing its menu when Alt is pressed and released
  const preventAltMenu = (evt) => {
    if (whiteboardActive && evt.key === "Alt") evt.preventDefault();
  };
  window.addEventListener("keydown", preventAltMenu);
  window.addEventListener("keyup", preventAltMenu);

  // releasing Shift finishes an open polygon
  window.addEventListener("keyup", (evt) => {
    if (evt.key === "Shift") finishPolygon();
  });
  window.addEventListener("blur", finishPolygon);

  // bind to undo (Ctrl/Cmd+Z) and redo (Ctrl/Cmd+Shift+Z, Ctrl+Y).
  // doesn't work with Reveal's key bindings,
  // due to CTRL/CMD modifier.
  window.addEventListener("keydown", function (evt) {
    if (evt.defaultPrevented || !whiteboardActive) return;
    if (!(evt.ctrlKey || evt.metaKey) || evt.altKey) return;

    const key = evt.key.toLowerCase();
    if (key === "z" && !evt.shiftKey) {
      if (!undoHistory.length) return;
      undo();
      return killEvent(evt);
    }
    if ((key === "z" && evt.shiftKey) || (key === "y" && !evt.shiftKey)) {
      if (!redoHistory.length) return;
      redo();
      return killEvent(evt);
    }
  });

  // whenever slide changes, update slideIndices and redraw
  Reveal.addEventListener("ready", setupSlides);
  Reveal.addEventListener("ready", slideChanged);
  Reveal.addEventListener("slidechanged", slideChanged);

  // whenever fragment changes, update stroke visibility
  Reveal.addEventListener("fragmentshown", fragmentChanged);
  Reveal.addEventListener("fragmenthidden", fragmentChanged);

  // eraser cursor has to be updated on resize (i.e. scale change)
  Reveal.addEventListener("resize", () => {
    // hide pen dialog
    hideColorPicker();
    // size of eraser cursor has to be adjusted
    createEraserCursor();
    // slide zoom might change
    slideZoom = slides.style.zoom || 1;
  });
}

/*****************************************************************
 * Setup key bindings
 ******************************************************************/

function setupKeyBindings() {
  Reveal.addKeyBinding(
    { keyCode: 46, key: "Delete", description: l10n.keybinds.clear },
    openClearDialog
  );

  Reveal.addKeyBinding(
    { keyCode: 76, key: "L", description: l10n.keybinds.laserpointer },
    toggleLaser
  );

  Reveal.addKeyBinding(
    { keyCode: 69, key: "E", description: l10n.keybinds.eraser },
    toggleEraser
  );

  Reveal.addKeyBinding(
    { keyCode: 87, key: "W", description: l10n.keybinds.whiteboard },
    toggleWhiteboard
  );

  // Bind colors to 7 keys, first one is foreground color
  for (let i = 0; i < 7; i++) {
    Reveal.addKeyBinding(
      {
        keyCode: 49 + i,
        key: String.fromCharCode(49 + i),
        description: l10n.keybinds.color + i
      },
      () => {
        selectPenColor(penColors[i === 0 ? 0 : i + 8]);
      }
    );
  }

  Reveal.addKeyBinding(
    { keyCode: 56, key: "8", description: l10n.keybinds.radius2 },
    () => {
      selectPenRadius(2);
    }
  );

  Reveal.addKeyBinding(
    { keyCode: 57, key: "9", description: l10n.keybinds.radius4 },
    () => {
      selectPenRadius(4);
    }
  );

  Reveal.addKeyBinding(
    { keyCode: 48, key: "0", description: l10n.keybinds.radius6 },
    () => {
      selectPenRadius(6);
    }
  );
}

/*****************************************************************
 * Export the plugin
 ******************************************************************/

const Plugin = {
  id: "whiteboard",

  init: (deck) => {
    // store reference to Reveal deck
    Reveal = deck;

    // read configuration options
    readConfig();

    // generate GUI
    createGUI();
    createLaserLayer();
    createGridPattern();
    setupCallbacks();
    setupKeyBindings();

    // generate cursors
    createLaserCursor();
    createEraserCursor();
    createPenCursor();

    // set default state
    toggleWhiteboard(false);
    selectTool(PEN);
    selectPenColor(penColors[0]);
    selectPenRadius(2);

    /* Allow the focused slides with scrollbar to be navigated with up & down arrow keys */

    const slidesElement = Reveal.getSlidesElement();

    const suppressor = (event) => {
      if (!slidesElement.classList.contains("needScrollbar")) {
        return;
      }
      if (
        event.code === "ArrowUp" ||
        event.code === "ArrowDown" ||
        event.code === "PageUp" ||
        event.code === "PageDown" ||
        event.code === "Space"
      ) {
        event.stopPropagation();
      }
    };

    slidesElement.addEventListener("keydown", suppressor);

    // load annotations
    return new Promise((resolve) => loadAnnotations().then(resolve));
  },

  saveAnnotations: saveAnnotations
};

export default Plugin;
