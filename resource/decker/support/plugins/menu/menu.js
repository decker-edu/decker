/**
 * A rewrite of the Slide Menu, inspired by the Reveal.js Slide Menu Plugin
 * made by Greg Denehy but leaving out a lot of configuration options and adding
 * accessibility features. The menu is a native modal <dialog>, which makes the
 * rest of the page inert, keeps focus inside, closes on ESC and restores focus.
 * Key events do not leave the open menu, such that neither Reveal nor other
 * plugins act on them behind it.
 *
 * Other plugins use getSlideList(), getListItemByID(), updateCurrentSlideMark()
 * and addPluginButton(), which init() attaches to the plugin object once the
 * menu exists.
 *
 * @author Sebastian Hauer
 */

// import functionality for light/dark mode
import * as colorScheme from "../../js/color-scheme.js";

const printMode = /print-pdf/i.test(window.location.search);

const LABELS = {
  en: {
    open_button_label: "Open Navigation Menu",
    home_button_label: "Go to Index Page",
    search_button_label: "Search in Slides",
    print_pdf_label: "Print PDF",
    print_button: "Export",
    cancel_button: "Cancel",
    toggle_colors_label: "Toggle Color Mode",
    toggle_fullscreen_label: "Toggle Fullscreen Mode",
    close_label: "Close Navigation Menu",
    no_title: "No Title",
    print_confirmation: "Leave presentation to export it to PDF?",
    navigationmenu_label: "Navigation Menu",
    navigation_list_label: "Slide List"
  },
  de: {
    open_button_label: "Navigationsmenü öffnen",
    home_button_label: "Zurück zur Materialübersicht",
    search_button_label: "In den Folien suchen",
    print_pdf_label: "Als PDF drucken",
    print_button: "Exportieren",
    cancel_button: "Abbrechen",
    toggle_colors_label: "Farbmodus umschalten",
    toggle_fullscreen_label: "Vollbildmodus an-/ausschalten",
    close_label: "Navigationsmenü schließen",
    no_title: "Kein Titel",
    print_confirmation: "Seite verlassen, um sie als PDF zu exportieren?",
    navigationmenu_label: "Navigationsmenü",
    navigation_list_label: "Folienliste"
  }
};

/* Module state, set up once in init() */
let reveal; // the Reveal instance
let l10n; // localized labels
let openButton; // opens the menu, placed in the top-left UI anchor
let dialog; // the menu, a modal <dialog>
let header; // toolbar with the menu buttons
let closeButton; // first toolbar button, focused on open
let slideList; // <ul> of slide links

/* ---------------------------------------------------------------------------
 * Opening and closing
 */

function isOpen() {
  return dialog.open;
}

function toggleMenu() {
  if (isOpen()) closeMenu();
  else openMenu();
}

/**
 * Opens the menu as modal dialog.
 */
function openMenu() {
  if (isOpen()) return;
  dialog.showModal();
  openButton.setAttribute("aria-expanded", "true");
  closeButton.setAttribute("tabindex", "0");
  closeButton.focus();
  slideList.querySelector("[aria-current]")?.scrollIntoView({
    block: "center",
    behavior: "instant",
    container: "nearest"
  });
}

/**
 * Closes the menu and cleans up immediately. The close event runs onClose()
 * again, which covers native closing (ESC).
 */
function closeMenu() {
  if (!isOpen()) return;
  dialog.close();
  onClose();
}

/**
 * Cleanup after closing, idempotent. Also the dialog's close event handler.
 */
function onClose() {
  // close event is async: skip if the dialog was reopened in the meantime
  if (isOpen()) return;
  for (const button of header.querySelectorAll("button")) {
    button.setAttribute("tabindex", "-1");
  }
  openButton.setAttribute("aria-expanded", "false");
}

/**
 * Keeps key events inside the open menu: Reveal's navigation and the
 * shortcuts of other plugins must not act behind it. (Reveal's keyboard is
 * not switched off via configure(), which would re-sync the whole deck.)
 * Native ESC handling is a default action and still closes the dialog.
 */
function keepKeysInside(event) {
  if (isOpen()) event.stopPropagation();
}

/**
 * Closes the menu on a click on the backdrop, which is reported as a click on
 * the dialog itself, outside of its box.
 */
function onDialogClick(event) {
  if (event.target !== dialog) return;
  const r = dialog.getBoundingClientRect();
  const inside =
    event.clientX >= r.left &&
    event.clientX <= r.right &&
    event.clientY >= r.top &&
    event.clientY <= r.bottom;
  if (!inside) closeMenu();
}

/* ---------------------------------------------------------------------------
 * Button actions
 */

/**
 * Navigate to index page
 */
function goToIndex() {
  const projectPath = Decker.meta.projectPath;
  const separator = projectPath.endsWith("/") ? "" : "/";
  window.location = projectPath + separator + "index.html";
}

/**
 * Closes the menu and opens (or focuses) the searchbar of the search plugin.
 */
function openSearchbar() {
  closeMenu();
  reveal.getPlugin("search")?.open();
}

/**
 * Reopens the tab with ?print-pdf to allow PDF printing, after confirmation
 * in Decker's dialog (the browser's confirm() as fallback).
 */
async function printPDF() {
  closeMenu();
  let confirmed;
  if (window.showWarningDialog) {
    const note = document.createElement("p");
    note.textContent = l10n.print_confirmation;
    const choice = await window.showWarningDialog(l10n.print_pdf_label, note, [
      { text: l10n.print_button, value: "PRINT" },
      { text: l10n.cancel_button, value: "CANCEL" }
    ]);
    confirmed = choice.submit === "PRINT";
  } else {
    confirmed = confirm(l10n.print_confirmation);
  }
  if (confirmed) {
    const url =
      location.protocol + "//" + location.host + location.pathname + "?print-pdf";
    window.open(url, "_self");
  }
}

function toggleFullscreen() {
  const request = document.fullscreenElement
    ? document.exitFullscreen()
    : document.documentElement.requestFullscreen();
  request.catch((error) => console.warn("fullscreen:", error));
}

/* ---------------------------------------------------------------------------
 * Keyboard navigation (roving tabindex in toolbar and slide list)
 */

function moveFocus(current, target) {
  current.setAttribute("tabindex", "-1");
  target.setAttribute("tabindex", "0");
  target.focus();
}

/**
 * Slide list: Up/Down move with wrap-around, Home/End jump to the first/last
 * slide, Tab moves to the toolbar.
 */
function onListKeydown(event) {
  if (event.key === "Tab" && !event.shiftKey) {
    event.preventDefault();
    header.querySelector('[tabindex="0"]')?.focus();
    return;
  }
  const current = document.activeElement;
  if (!isOpen() || !current?.classList.contains("slide-link")) return;
  const item = current.parentElement;
  let targetItem;
  switch (event.key) {
    case "ArrowUp":
      targetItem = item.previousElementSibling ?? slideList.lastElementChild;
      break;
    case "ArrowDown":
      targetItem = item.nextElementSibling ?? slideList.firstElementChild;
      break;
    case "Home":
      targetItem = slideList.firstElementChild;
      break;
    case "End":
      targetItem = slideList.lastElementChild;
      break;
    default:
      return;
  }
  moveFocus(current, targetItem.firstElementChild);
  event.preventDefault();
}

/**
 * Toolbar: arrow keys move with wrap-around, Shift+Tab moves to the slide list.
 */
function onHeaderKeydown(event) {
  if (event.key === "Tab" && event.shiftKey) {
    event.preventDefault();
    slideList.querySelector('[tabindex="0"]')?.focus();
    return;
  }
  const current = document.activeElement;
  if (!current || current.parentElement !== header) return;
  let target;
  switch (event.key) {
    case "ArrowLeft":
    case "ArrowUp":
      target = current.previousElementSibling ?? header.lastElementChild;
      break;
    case "ArrowRight":
    case "ArrowDown":
      target = current.nextElementSibling ?? header.firstElementChild;
      break;
    default:
      return;
  }
  moveFocus(current, target);
  event.preventDefault();
}

/* ---------------------------------------------------------------------------
 * Slide list
 */

function createSlideList() {
  const list = document.createElement("ul");
  list.className = "slide-list";
  list.setAttribute("aria-label", l10n.navigation_list_label);
  document.querySelectorAll(".slides > section").forEach((slide, h) => {
    const subslides = slide.querySelectorAll("section");
    if (subslides.length > 0) {
      subslides.forEach((subslide, v) => {
        list.appendChild(createListItem(subslide, h, v));
      });
    } else {
      list.appendChild(createListItem(slide, h, undefined));
    }
  });
  list.addEventListener("keydown", onListKeydown);
  return list;
}

/**
 * A separator slide has class .section or a single h1 as its only content.
 */
function isSectionSlide(slide) {
  const h1 = slide.querySelector("h1");
  return (
    slide.classList.contains("section") ||
    (!!h1 && h1.parentElement.children.length === 1)
  );
}

/**
 * Creates a single list item for the slide list. Built via DOM API: titles
 * are plain text and must not be parsed as HTML.
 */
function createListItem(slide, h, v) {
  const title = `${h + 1}.${v !== undefined ? v + 1 : ""} ${getTitle(slide)}`;

  const item = document.createElement("li");
  item.className = "slide-list-item";
  if (isSectionSlide(slide)) item.classList.add("separator-slide");
  item.dataset.slideH = h;
  if (v !== undefined) item.dataset.slideV = v;
  item.dataset.slideId = slide.id;

  const link = document.createElement("a");
  link.className = "slide-link";
  // slides without id: Reveal's index URL (#/h or #/h/v, zero-based)
  link.href = slide.id
    ? "#" + slide.id
    : `#/${h}${v !== undefined ? "/" + v : ""}`;
  link.target = "_self";
  link.textContent = title;
  link.addEventListener("click", closeMenu);
  item.appendChild(link);
  return item;
}

/**
 * Tries to retrieve the title of a slide by various means.
 */
function getTitle(section) {
  const title =
    getTitleFromAttributesOrChildren(section, "h1, h2, h3, h4, h5") ||
    getTitleFromSectionContent(section);
  return title?.replace(/\s+/g, " ").trim() || l10n.no_title;
}

/**
 * Taken from Greg Denehy's Menu Plugin. Tries to find a title by going through
 * data-menu-title attribute of the given section, finding any element with the
 * class .menu-title or checking if there is an element with the custom selector
 * in the slide. If there is none, returns undefined.
 */
function getTitleFromAttributesOrChildren(section, selector) {
  return (
    section.getAttribute("data-menu-title") ||
    section.getAttribute("menu-title") ||
    section.querySelector(".menu-title")?.textContent ||
    section.querySelector(selector)?.textContent
  );
}

/**
 * Taken from Greg Denehy's Menu Plugin.
 * Searches the content of a slide for any text and uses that as a title.
 */
function getTitleFromSectionContent(section) {
  // Collect visible text only: skip speaker notes, scripts and math source.
  const skip = "aside.notes, script, style, .math, mjx-container";
  const walker = document.createTreeWalker(section, NodeFilter.SHOW_TEXT, {
    acceptNode: (node) =>
      node.parentElement?.closest(skip)
        ? NodeFilter.FILTER_REJECT
        : NodeFilter.FILTER_ACCEPT
  });
  const parts = [];
  while (walker.nextNode()) parts.push(walker.currentNode.nodeValue);
  const text = parts.join(" ").replace(/\s+/g, " ").trim();
  if (!text) return undefined;
  // limit to 16 chars plus any consecutive non-whitespace chars (to avoid breaking words)
  const short = text.replace(/^(.{16}\S*).*/, "$1");
  return short.length < text.length ? short + "..." : short;
}

/* ---------------------------------------------------------------------------
 * API for other plugins
 */

function getSlideList() {
  return slideList.childNodes;
}

function getListItemByID(slideid) {
  if (!slideid) return undefined;
  return (
    slideList.querySelector(`li[data-slide-id="${CSS.escape(slideid)}"]`) ??
    undefined
  );
}

/**
 * The list item of a slide, by its id or, if it has none, by its indices.
 */
function getListItem(slide) {
  if (!slide) return undefined;
  if (slide.id) return getListItemByID(slide.id);
  const { h, v } = reveal.getIndices(slide);
  return [...slideList.querySelectorAll(`li[data-slide-h="${h}"]`)].find(
    (li) => li.dataset.slideV === undefined || Number(li.dataset.slideV) === v
  );
}

/**
 * Marks the given (or Reveal's current) slide as current in the list.
 */
function updateCurrentSlideMark(slide) {
  for (const item of slideList.childNodes) {
    const link = item.querySelector("a");
    link.removeAttribute("aria-current");
    link.setAttribute("tabindex", "-1");
  }
  slide ??= reveal.getCurrentSlide();
  const link = getListItem(slide)?.querySelector("a");
  if (link) {
    link.setAttribute("aria-current", "page");
    link.setAttribute("tabindex", "0");
  }
}

/**
 * Creates a button. The callback is skipped while the button is aria-disabled.
 * button.setLabel(value) updates title and aria-label.
 */
function createButton(id, classes, label, callback) {
  const button = document.createElement("button");
  button.id = id;
  button.className = "fa-button " + classes;
  button.setLabel = (value) => {
    button.title = value;
    button.setAttribute("aria-label", value);
  };
  button.setLabel(label);
  button.addEventListener("click", (event) => {
    if (button.ariaDisabled !== "true") callback(event);
  });
  return button;
}

/**
 * Adds a button to the menu's toolbar. Exposed as addPluginButton().
 */
function addMenuButton(id, classes, title, callback) {
  const button = createButton(id, classes, title, callback);
  button.setAttribute("tabindex", "-1");
  header.appendChild(button);
  return button;
}

/* ---------------------------------------------------------------------------
 * Construction
 */

function createMenu() {
  openButton = createButton(
    "decker-menu-button",
    "fas fa-bars",
    l10n.open_button_label,
    toggleMenu
  );
  openButton.setAttribute("aria-haspopup", "dialog");
  openButton.setAttribute("aria-expanded", "false");
  openButton.setAttribute("aria-controls", "decker-menu");

  dialog = document.createElement("dialog");
  dialog.id = "decker-menu";
  dialog.className = "decker-menu";
  dialog.setAttribute("aria-label", l10n.navigationmenu_label);
  dialog.addEventListener("close", onClose);
  dialog.addEventListener("click", onDialogClick);
  dialog.addEventListener("keydown", keepKeysInside);
  dialog.addEventListener("keypress", keepKeysInside);

  header = document.createElement("div");
  header.className = "menu-header";
  header.setAttribute("role", "toolbar");
  header.addEventListener("keydown", onHeaderKeydown);
  dialog.appendChild(header);

  closeButton = addMenuButton(
    "decker-menu-close-button",
    "fas fa-times-circle",
    l10n.close_label,
    closeMenu
  );
  const homeButton = addMenuButton(
    "decker-menu-index-button",
    "fas fa-home",
    l10n.home_button_label,
    goToIndex
  );
  const searchButton = addMenuButton(
    "decker-menu-search-button",
    "fas fa-search",
    l10n.search_button_label,
    openSearchbar
  );
  const colorButton = addMenuButton(
    "decker-menu-color-button",
    "fas",
    l10n.toggle_colors_label,
    () => colorScheme.toggleColor()
  );
  const fullscreenButton = addMenuButton(
    "decker-menu-fullscreen-button",
    "fas fa-up-right-and-down-left-from-center",
    l10n.toggle_fullscreen_label,
    toggleFullscreen
  );
  const printButton = addMenuButton(
    "decker-menu-print-button",
    "fas fa-print",
    l10n.print_pdf_label,
    printPDF
  );

  if (Decker.isElectron()) printButton.ariaDisabled = "true";
  if (!Decker.meta?.projectPath) homeButton.ariaDisabled = "true";
  if (!reveal.hasPlugin("search")) searchButton.ariaDisabled = "true";
  const colorSetting = Decker.meta?.colorscheme;
  if (colorSetting === "light" || colorSetting === "dark")
    colorButton.ariaDisabled = "true";

  if (document.fullscreenEnabled) {
    // Sync icon with actual state, also when fullscreen is left via ESC
    document.addEventListener("fullscreenchange", () => {
      const full = !!document.fullscreenElement;
      fullscreenButton.classList.toggle("fa-down-left-and-up-right-to-center", full);
      fullscreenButton.classList.toggle("fa-up-right-and-down-left-from-center", !full);
      // The fullscreen element enters the top layer above the open dialog:
      // reopen the dialog to bring it back on top.
      if (full && isOpen()) {
        closeMenu();
        openMenu();
      }
    });
  } else {
    // e.g. iPhone Safari: no Fullscreen API
    fullscreenButton.ariaDisabled = "true";
  }

  slideList = createSlideList();
  dialog.appendChild(slideList);
}

const plugin = () => ({
  id: "decker-menu",
  init(deck) {
    if (printMode) return;
    reveal = deck;
    l10n = LABELS[Decker.uiLanguage()] ?? LABELS.en;

    createMenu();
    document.body.prepend(dialog);

    // API for other plugins, only available if the menu exists
    Object.assign(this, {
      getSlideList,
      getListItemByID,
      updateCurrentSlideMark,
      addPluginButton: addMenuButton
    });

    reveal.addEventListener("slidechanged", (event) => {
      updateCurrentSlideMark(event.currentSlide);
    });
    reveal.addEventListener("ready", () => updateCurrentSlideMark());

    if (!reveal.hasPlugin("ui-anchors")) {
      console.log("no decker ui anchor plugin loaded");
      return;
    }
    reveal.getPlugin("ui-anchors").placeButton(openButton, "TOP_LEFT");
  }
});

export default plugin;
