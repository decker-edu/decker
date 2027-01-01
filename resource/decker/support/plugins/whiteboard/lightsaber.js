/*****************************************************************
 *
 *  Lightsaber for the whiteboard plugin (option lightsaber):
 *  replaces the laser cursor by a 3D lightsaber that follows the
 *  pointer with its blade tip; pressing pushes the blade into the slide.
 *
 *  All functions do nothing until init() is called, i.e., while the
 *  lightsaber is disabled. Its style (lightsaber.css) is only loaded
 *  by init().
 *
 *  License: MIT license
 *
 ******************************************************************/

// saber element (null while disabled)
let saber = null;

// slide scale (function), the saber's size scales like the slide
let slideScale = () => 1;

// position of a pointer event in the viewport's coordinates (function)
let viewportPoint = (evt) => [evt.clientX, evt.clientY];

// pointer position, applied to the saber only while it is visible
// (no style changes on every pointer move while it is hidden)
let saberX = 0;
let saberY = 0;

/*
 * create the saber (hidden) on the viewport and load its style;
 * scale: function returning the current slide scale,
 * point: function mapping a pointer event to viewport coordinates
 * (they differ from client coordinates while the zoom plugin scales the body)
 */
export function init(viewport, scale, point) {
  slideScale = scale;
  if (point) viewportPoint = point;

  // style next to this module, wherever the plugin is served from
  const link = document.createElement("link");
  link.rel = "stylesheet";
  link.href = new URL("./lightsaber.css", import.meta.url).href;
  document.head.appendChild(link);

  saber = document.createElement("div");
  saber.id = "whiteboardLightsaber";
  // shadow and spark first: behind the blade
  saber.innerHTML =
    '<div class="saber-shadow"></div>' +
    '<div class="saber-spark"></div>' +
    '<div class="saber-body">' +
    '<div class="saber-blade"></div>' +
    '<div class="saber-hilt"></div>' +
    "</div>";

  // add the saber only once its style is loaded: added before, it would be
  // visible unstyled, and the style's arrival would start the hide
  // transition (the saber would flash up on loading the deck)
  link.addEventListener("load", () => viewport.appendChild(saber), {
    once: true
  });
}

// follow the pointer (blade tip at the pointer position)
export function move(evt) {
  if (!saber) return;
  [saberX, saberY] = viewportPoint(evt);
  if (saber.classList.contains("visible")) place();
}

function place() {
  saber.style.translate = saberX + "px " + saberY + "px";
}

export function show() {
  if (!saber) return;
  // size scales like the slide
  saber.style.setProperty("--u", slideScale() + "px");
  place();
  saber.classList.add("visible");
}

// hide: the blade retracts, then the saber fades out (see CSS)
export function hide() {
  saber?.classList.remove("visible");
}

// push the blade into the slide (laser stroke starts)
export function press(evt) {
  if (!saber) return;
  move(evt);
  show();
  saber.classList.add("pressed");
}

// pull the blade out of the slide
export function release() {
  saber?.classList.remove("pressed");
}

export function isPressed() {
  return !!saber?.classList.contains("pressed");
}
