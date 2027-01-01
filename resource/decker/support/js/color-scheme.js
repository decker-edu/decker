/**
 * this module allows to set light mode and dark mode
 * through either system-wide preferences or by
 * setting them explicitly through JS
 *
 * @author Mario Botsch
 */

// Fixed color scheme from meta data (colorscheme: light / dark), or null for
// auto. Read on every call, since a plugin may fix it after initialization
// (e.g., the starwars plugin forces dark mode and then calls updateHTML).
function fixedMode() {
  const setting = window.Decker?.meta?.colorscheme;
  return setting === "light" || setting === "dark" ? setting : null;
}

function systemMode() {
  return window.matchMedia?.("(prefers-color-scheme: dark)").matches
    ? "dark"
    : "light";
}

// sessionStorage may throw (e.g., in sandboxed iframes)
function storedMode() {
  try {
    const mode = sessionStorage.getItem("color-mode");
    return mode === "light" || mode === "dark" ? mode : null;
  } catch {
    return null;
  }
}

function storeMode(mode) {
  try {
    sessionStorage.setItem("color-mode", mode);
  } catch {}
}

// Set "light" or "dark" as class on <html>, and the native color-scheme,
// such that scrollbars, form controls, and dialogs follow as well.
function applyMode(mode) {
  const root = document.documentElement;
  root.classList.toggle("dark", mode === "dark");
  root.classList.toggle("light", mode !== "dark");
  root.style.colorScheme = mode;
}

// Apply the current color mode: fixed setting > user's choice > system.
export function updateHTML() {
  applyMode(fixedMode() || storedMode() || systemMode());
}

// Toggle between light and dark mode, unless the color scheme is fixed.
export function toggleColor() {
  if (fixedMode()) return;
  const mode = document.documentElement.classList.contains("dark")
    ? "light"
    : "dark";
  storeMode(mode);
  applyMode(mode);
}

// Set up color scheme handling.
export function initialize() {
  window
    .matchMedia?.("(prefers-color-scheme: dark)")
    .addEventListener("change", updateHTML);
  updateHTML();
}

// finally call initialize
initialize();
