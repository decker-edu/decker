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

import * as board from "./board.js";
import { l10n } from "./l10n.js";
import * as saber from "./lightsaber.js";

// reference to Reveal object
let Reveal;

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

// different cursors used by whiteboard
let eraserCursor;
let eraserRadius = 10;
let laserCursor;
let penCursor;
let currentCursor;

// lightsaber instead of the laser cursor (option lightsaber, lightsaber.js)
let lightsaber = false;

// color of laser cursor, laser strokes, and lightsaber (option lasercolor)
let laserColor = "red";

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
const printMode = /print-pdf/i.test(window.location.search);

// whiteboard SVG of the current slide (edited by board.js)
let svg = null;

// global whiteboard status
let whiteboardActive = false;

// currently active fragment
let currentFragmentIndex = 0;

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
  // width of slides container, see fitScrollbar()
  slides.style.setProperty("--whiteboard-slides-width", pageWidth + "px");
  board.setScale(Reveal.getScale());

  // autosave is on by default
  autosave = config.autosave ?? true;

  // autotoggle is off by default
  autoToggle = config.autotoggle ?? false;

  // lightsaber is off by default
  lightsaber = config.lightsaber ?? false;

  // laser color (laser cursor, laser strokes, lightsaber), used by CSS
  laserColor = config.lasercolor || "red";
  document.documentElement.style.setProperty(
    "--whiteboard-laser-color",
    laserColor
  );
}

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
    (lightsaber ? "fas fa-wand-magic-sparkles" : "fas fa-circle-dot") +
      " radiobutton",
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
    let b = document.createElement("button");
    b.className = "fa-button whiteboard fas fa-circle";
    b.onclick = (evt) => {
      selectPenRadius(r);
      evt.stopImmediatePropagation();
    };
    b.dataset.radius = r;
    b.setAttribute("role", "radio");
    b.setAttribute("aria-checked", String(r === penWidth));
    b.title = l10n.pick_radius + ": " + r;
    b.setAttribute("aria-label", l10n.pick_radius + ": " + r);
    colorPicker.appendChild(b);
  }
  updateRadiusButtons();
}

// pen width buttons show dots of the pen's size (scaled like the slide)
function updateRadiusButtons() {
  const slideScale = Reveal.getScale();
  colorPicker.querySelectorAll("[data-radius]").forEach((b) => {
    b.style.fontSize = b.dataset.radius * slideScale + "px";
  });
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
    board.closePolygon();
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

  // setup color gradient: laser color, lighter in the center
  const [r, g, b] = rgbColor(laserColor);
  const light = (c) => Math.round(c + (255 - c) * 0.4);
  let col1 = `rgba(${light(r)}, ${light(g)}, ${light(b)}, 1.0)`;
  let col2 = `rgba(${r}, ${g}, ${b}, 0.9)`;
  let col3 = `rgba(${r}, ${g}, ${b}, 0.7)`;
  let col4 = `rgba(${r}, ${g}, ${b}, 0.0)`;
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

/*
 * RGB components of a CSS color (also var(...)), resolved by the browser
 * and drawn into a pixel (works for any color syntax)
 */
function rgbColor(color) {
  const probe = document.createElement("div");
  probe.style.color = color;
  slides.appendChild(probe);
  const computed = getComputedStyle(probe).color;
  probe.remove();

  const canvas = document.createElement("canvas");
  canvas.width = canvas.height = 1;
  const ctx = canvas.getContext("2d");
  ctx.fillStyle = computed;
  ctx.fillRect(0, 0, 1, 1);
  return Array.from(ctx.getImageData(0, 0, 1, 1).data.slice(0, 3));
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

// cursor of the selected tool
function toolCursor() {
  switch (tool) {
    case PEN:
      return penCursor;
    case ERASER:
      return eraserCursor;
    case LASER:
      return laserCursor;
  }
}

// select a cursor
function selectCursor(cur) {
  currentCursor = cur;
}

// show currently selected cursor
// (the lightsaber replaces the laser cursor)
function showCursor(cur) {
  if (cur != undefined) selectCursor(cur);
  const useSaber = lightsaber && currentCursor === laserCursor;
  slides.style.cursor = useSaber ? "none" : currentCursor;
  if (useSaber) saber.show();
  else saber.hide();
}

// hide cursor (a pressed lightsaber stays visible)
function hideCursor() {
  slides.style.cursor = "none";
  if (!saber.isPressed()) saber.hide();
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
  fitScrollbar();

  // show buttons, whiteboard button now closes the whiteboard
  buttons.classList.add("active");
  buttonWhiteboard.classList.replace("fa-edit", "fa-xmark");

  // activate SVG
  if (svg) {
    svg.style.pointerEvents = "auto";
  }
}

function disableWhiteboard() {
  board.stopStroke();
  whiteboardActive = false;
  clearTimeout(autoToggleTimer);

  // hide scrollbar
  slides.classList.remove("whiteboard-active");
  fitScrollbar();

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
  saber.release();
  saber.hide();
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
    if (board.activity() == "polygon") return;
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

/*
 * the scrollbar (slide with extra pages) must not narrow the slide:
 * widen the slides container by its width, via a CSS variable used for
 * .needScrollbar (Reveal's layout resets the inline width on slide changes);
 * the scrollbar is styled, i.e., wider, while the whiteboard is active
 */
function fitScrollbar() {
  const scrollbar = slides.classList.contains("needScrollbar")
    ? slides.offsetWidth - slides.clientWidth
    : 0;
  slides.style.setProperty(
    "--whiteboard-slides-width",
    pageWidth + scrollbar + "px"
  );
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

  // widen slides container by the scrollbar
  fitScrollbar();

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
  board.stopStroke();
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
  board.clearBoard();
  setWhiteboardHeight(pageHeight);
}

/*
 * delete annotations on all slides (cannot be undone,
 * the undo history only covers the current slide)
 */
function clearAllSlides() {
  board.stopStroke();
  let removed = false;
  slides.querySelectorAll("svg.whiteboard").forEach((other) => {
    other.querySelectorAll(":scope > path, :scope > rect").forEach((el) => {
      el.remove();
      removed = true;
    });
  });
  board.clearHistory();
  if (svg) setWhiteboardHeight(pageHeight);
  if (removed) needToSave(true);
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

// (the history itself is kept by board.js, its actions are l10n keys)

function updateUndoButtons() {
  const undoAction = board.undoAction();
  buttonUndo.ariaDisabled = String(!undoAction);
  buttonUndo.title = undoAction
    ? l10n.undo + ": " + l10n[undoAction]
    : l10n.undo;
  buttonUndo.setAttribute("aria-label", buttonUndo.title);

  const redoAction = board.redoAction();
  buttonRedo.ariaDisabled = String(!redoAction);
  buttonRedo.title = redoAction
    ? l10n.redo + ": " + l10n[redoAction]
    : l10n.redo;
  buttonRedo.setAttribute("aria-label", buttonRedo.title);
}

// undo/redo replace the board's content: adjust its height
function undo() {
  if (board.undo()) adjustWhiteboardHeight();
}

function redo() {
  if (board.redo()) adjustWhiteboardHeight();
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
 * save annotations to the browser's downloads folder
 */
function downloadAnnotations(blob, url) {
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
}

/*
 * save annotations: upload to the decker server, and download them
 * unless the local decker server stored them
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

  // without the local decker server, download right away: when leaving
  // the page, there is no time to wait for the upload to fail
  const localServer = !!window.Decker?.isLocalServer?.();
  if (!localServer) downloadAnnotations(blob, url);

  // upload to decker server
  // (keepalive lets the request survive page unload, but browsers reject
  // keepalive requests with bodies above 64 KiB, so use it only below that)
  let error = null;
  try {
    const response = await fetch(url, {
      method: "PUT",
      body: blob,
      keepalive: blob.size < 64 * 1024
    });
    if (!response.ok) error = "HTTP " + response.status;
  } catch (err) {
    error = err;
  }

  if (!error) {
    console.log("whiteboard annotations saved to deck directory");
    return;
  }
  saveFailed = true;
  needToSave(true);
  console.warn("whiteboard annotations could not be saved to decker: " + error);
  // keep them in the downloads folder instead
  if (localServer) downloadAnnotations(blob, url);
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

// options of a new stroke: pen and fragment
function strokeOptions(laser) {
  return {
    laser: laser,
    color: penColor,
    width: penWidth,
    fragment: currentFragmentIndex
  };
}

function pointerdown(evt) {
  // only when whiteboard is active
  if (!whiteboardActive) return;

  // open polygon: pressing starts the next corner
  if (board.activity() == "polygon") {
    board.beginPolygonVertex();
    if (board.isLaser()) saber.press(evt);
    capturePointer(evt);
    return killEvent(evt);
  }

  const mode = pointerMode(evt);
  switch (mode) {
    case ERASER:
      clearTimeout(hideCursorTimeout);
      if (evt.pointerType == "pen") hideCursor();
      else showCursor(eraserCursor);
      capturePointer(evt);
      board.endErase();
      if (evt.altKey) board.startEraserLasso(evt);
      else board.erase(evt, eraserRadius);
      return killEvent(evt);

    case LASER:
    case PEN:
      clearTimeout(hideCursorTimeout);
      hideCursor();
      capturePointer(evt);
      if (mode == LASER) saber.press(evt);
      board.startStroke(evt, strokeOptions(mode == LASER));
      return killEvent(evt);
  }
}

/*
 * laser strokes may also start outside the slide, on the empty area
 * around it (Reveal element or slide backgrounds, not on UI elements);
 * the pointer is then captured by the board, whose listeners continue the stroke
 */
function marginPointer(evt) {
  if (!whiteboardActive || !svg || board.activity()) return;
  const reveal = Reveal.getRevealElement();
  if (evt.target !== reveal && !evt.target.closest(".backgrounds")) return;
  if (inputMode(evt) !== LASER) return;
  capturePointer(evt);
  saber.press(evt);
  board.startStroke(evt, strokeOptions(true));
  // without capture, the board would never see this stroke's events
  if (!svg.hasPointerCapture(evt.pointerId)) {
    board.stopStroke();
    saber.release();
  }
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

  // a running activity on the board keeps its mode until contact is lost,
  // whatever buttons are pressed or released in between
  const activity = board.activity();
  if (activity) {
    if (evt.target != svg) return;
    switch (activity) {
      // open polygon: line from the last corner follows the pointer,
      // also while hovering
      case "polygon":
        if (evt.pointerType == "mouse") {
          showCursor();
          triggerHideCursor();
        } else {
          hideCursor();
        }
        board.previewPolygonEdge(evt);
        break;

      // eraser lasso: until the stylus (tip or eraser end) or mouse is lifted
      case "lasso":
        if (!evt.buttons) return pointerup(evt);
        board.extendEraserLasso(evt);
        break;

      // pen or laser stroke
      case "stroke":
        if (contactLost(evt)) return pointerup(evt);
        board.continueStroke(evt);
        break;
    }
    return killEvent(evt);
  }

  const mode = pointerMode(evt);
  switch (mode) {
    case MOVE:
      // hovering: the next eraser contact starts a new swipe
      board.endErase();
      if (evt.pointerType == "pen") {
        clearTimeout(hideCursorTimeout);
        hideCursor();
        // unlike the cursor, the lightsaber is shown for a hovering stylus
        if (tool == LASER) saber.show();
      } else {
        showCursor();
        triggerHideCursor();
      }
      return;

    case ERASER:
      // e.g. middle mouse button pressed while moving: no pointerdown
      capturePointer(evt);
      if (evt.altKey) board.startEraserLasso(evt);
      else board.erase(evt, eraserRadius);
      return killEvent(evt);

    case LASER:
      // stylus button pressed while hovering (pointerdown with button 2 only),
      // then the tip touches down: no additional pointerdown
      capturePointer(evt);
      saber.press(evt);
      board.startStroke(evt, strokeOptions(true));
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
  const activity = board.activity();
  if (activity == "polygon" && evt.type != "pointerup") {
    if (evt.type == "pointercancel") {
      board.stopStroke();
      saber.release();
    }
    return;
  }

  // Shift: add corner to polygon, otherwise finish eraser lasso or stroke
  const drawing = activity == "stroke" || activity == "polygon";
  if (drawing && evt.type == "pointerup" && evt.shiftKey) {
    board.addPolygonVertex(evt);
  } else {
    board.finishEraserLasso();
    board.stopStroke(evt);
  }

  // lightsaber: pulled out of the slide (also between polygon corners),
  // gone when the pointer leaves the board
  saber.release();
  if (evt.type == "pointerout") saber.hide();

  // select cursor based on tool (NOT pointerMode!)
  selectCursor(toolCursor());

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
  board.stopStroke();
  saber.release();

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
    board.clearLaserStrokes();

    // setup and show current slide's SVG (adjust slide height before!),
    // which is the one to edit
    setupSVG();
    svg.style.display = "block";
    board.setBoard(svg);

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
    board.clearHistory();

    // just to be sure, update slide scale
    board.setScale(Reveal.getScale());
  }
}

// register all event listeners to window and Reveal deck
function setupCallbacks() {
  // setup pointer events
  slides.addEventListener("pointerdown", pointerdown, true);
  slides.addEventListener("pointermove", pointermove);

  // lightsaber follows the pointer (capture: before strokes kill the event)
  if (lightsaber) slides.addEventListener("pointermove", saber.move, true);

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
    if (evt.key === "Shift") board.finishPolygon();
  });
  window.addEventListener("blur", board.finishPolygon);

  // bind to undo (Ctrl/Cmd+Z) and redo (Ctrl/Cmd+Shift+Z, Ctrl+Y).
  // doesn't work with Reveal's key bindings,
  // due to CTRL/CMD modifier.
  window.addEventListener("keydown", function (evt) {
    if (evt.defaultPrevented || !whiteboardActive) return;
    if (!(evt.ctrlKey || evt.metaKey) || evt.altKey) return;

    const key = evt.key.toLowerCase();
    if (key === "z" && !evt.shiftKey) {
      if (!board.undoAction()) return;
      undo();
      return killEvent(evt);
    }
    if ((key === "z" && evt.shiftKey) || (key === "y" && !evt.shiftKey)) {
      if (!board.redoAction()) return;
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

  // pen and eraser cursors have to be updated on resize (i.e. scale change)
  Reveal.addEventListener("resize", () => {
    // hide pen dialog
    hideColorPicker();
    // size of pen and eraser cursors and of width buttons has to be adjusted
    createEraserCursor();
    createPenCursor();
    selectCursor(toolCursor());
    updateRadiusButtons();
    // slide scale changes (laser stroke width)
    board.setScale(Reveal.getScale());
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
        description: l10n.keybinds.color + (i + 1)
      },
      () => {
        // (ignored if there is no such color, see option colors)
        const color = penColors[i === 0 ? 0 : i + 8];
        if (color) selectPenColor(color);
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

    // board editing (strokes, eraser, undo): settings and callbacks
    board.initBoard({
      page: { width: pageWidth, height: pageHeight },
      changed: () => needToSave(true),
      historyChanged: updateUndoButtons
    });

    // generate GUI
    createGUI();
    board.createLaserLayer(Reveal.getViewportElement());
    if (lightsaber) {
      saber.init(
        Reveal.getViewportElement(),
        () => Reveal.getScale(),
        board.laserPoint
      );
    }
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
