// Entry point, called by the index templates via <body onload="initIndexPage()">
function initIndexPage() {
  insertAdditionalLinks();
  loadSources();
}

// UI labels of the index page, by language
const L10N = {
  en: {
    slideMode: "open in slide mode",
    presenterMode: "open in presenter mode",
    handoutMode: "open in handout mode",
    a11yMode: "open in accessibility mode",
    pdfExport: "export as PDF",
    openDeck: (title) =>
      `Open slide deck ${title}: Press Enter to choose view mode.`,
    progressNew: "New slide deck.\n0% watched.\nClick to toggle\nbetween 100% and 0%.",
    progress: (percent) =>
      `${percent}% watched.\nClick to toggle\nbetween 100% and 0%.`,
  },
  de: {
    slideMode: "In Folien-Modus öffnen",
    presenterMode: "Im Präsentationsmodus öffnen",
    handoutMode: "Im Handout-Modus öffnen",
    a11yMode: "In barrierearmer Darstellung öffnen",
    pdfExport: "Als PDF exportieren",
    openDeck: (title) =>
      `Foliensatz ${title} öffnen: Drücke Eingabe, um Betrachtungsmodus auszuwählen.`,
    progressNew:
      "Neuer Foliensatz.\n0% betrachtet.\nKlicken zum Wechseln\nzwischen 100% und 0%.",
    progress: (percent) =>
      `${percent}% betrachtet.\nKlicken zum Wechseln\nzwischen 100% und 0%.`,
  },
};

function l10n() {
  return L10N[Decker.uiLanguage()] || L10N.en;
}

// localStorage may be unavailable or throw (e.g., in sandboxed iframes)
function storageGet(key) {
  try {
    return localStorage.getItem(key);
  } catch {
    return null;
  }
}

function storageSet(key, value) {
  try {
    localStorage.setItem(key, value);
  } catch {}
}

function hasStorage() {
  try {
    return !!window.localStorage;
  } catch {
    return false;
  }
}

async function resourceExists(url) {
  try {
    const response = await fetch(url, { method: "HEAD" });
    return response.status === 200;
  } catch {
    return false;
  }
}

// URL without query and fragment, for comparing links
function bareUrl(url) {
  return url.origin + url.pathname;
}

// Finds the deck (from Decker.meta.decks) that the URL points to. Deck URLs are
// relative to the project root, which is at projectPath relative to this page.
function findDeck(url) {
  const decks = Decker.meta.decks?.["by-title"] || [];
  const root = new URL(
    (Decker.meta.projectPath || ".").replace(/\/?$/, "/"),
    location.href
  );
  const target = bareUrl(url);
  return decks.find((deck) => bareUrl(new URL(deck.url, root)) === target);
}

function addModeLink(container, href, classes, label) {
  const link = document.createElement("a");
  link.href = href;
  link.classList.add(...classes);
  link.title = link.ariaLabel = label;
  container.appendChild(link);
  return link;
}

// Adds links for the other view modes (presenter, handout, a11y, pdf)
function setupModeLinks(container, url) {
  const links = Decker.meta.index?.links || [];
  const labels = l10n();

  if (links.includes("presenter"))
    addModeLink(
      container,
      url.pathname + "?presenter",
      ["fas", "fa-chalkboard-teacher"],
      labels.presenterMode
    );

  if (links.includes("handout"))
    addModeLink(
      container,
      url.pathname + "?handout",
      ["handout-link"],
      labels.handoutMode
    );

  if (links.includes("a11y"))
    addModeLink(
      container,
      url.pathname + "?a11y",
      ["fas", "fa-universal-access"],
      labels.a11yMode
    );

  // disabled until the PDF is known to exist
  if (links.includes("pdf")) {
    const pdf = url.pathname.replace(/\.html$/, ".pdf");
    const pdfLink = addModeLink(
      container,
      pdf,
      ["fas", "fa-file-pdf"],
      labels.pdfExport
    );
    pdfLink.setAttribute("aria-disabled", true);
    resourceExists(pdf).then((pdfExists) => {
      pdfLink.setAttribute("aria-disabled", !pdfExists);
    });
  }
}

// Moves focus to the .icons container in the previous/next table row
function focusIconsInRow(container, direction, event) {
  const row = container.closest("tr");
  const otherRow =
    direction < 0 ? row?.previousElementSibling : row?.nextElementSibling;
  const icons = otherRow?.querySelector(".icons");
  if (icons) {
    event.preventDefault();
    event.stopPropagation();
    icons.focus();
  }
}

function setupKeyboardNavigation(container) {
  for (const child of container.children) child.tabIndex = -1;
  container.tabIndex = 0;

  container.addEventListener("keydown", (event) => {
    if (container.contains(document.activeElement)) {
      const sibling =
        event.code === "ArrowRight"
          ? document.activeElement.nextElementSibling
          : event.code === "ArrowLeft"
          ? document.activeElement.previousElementSibling
          : null;
      if (sibling) {
        event.preventDefault();
        event.stopPropagation();
        sibling.focus();
      }
    }
    if (event.code === "ArrowDown") focusIconsInRow(container, 1, event);
    if (event.code === "ArrowUp") focusIconsInRow(container, -1, event);
  });

  // Enter on the container makes its links focusable and focuses the first
  container.addEventListener("keyup", (event) => {
    if (event.target !== container) return;
    if (event.key === "Enter") {
      event.preventDefault();
      event.stopPropagation();
      for (const child of container.children) child.tabIndex = 0;
      container.removeAttribute("tabindex");
      container.children[0].focus();
    }
  });

  // leaving the container makes it a single tab stop again
  container.addEventListener("focusout", (event) => {
    if (container.contains(event.relatedTarget)) return;
    container.tabIndex = 0;
    for (const child of container.children) child.tabIndex = -1;
  });
}

function insertAdditionalLinks() {
  const selector = Decker.meta.index?.selector || "a[href$='-deck.html']";
  const insert = Decker.meta.index?.progress?.insert || "after";
  const labels = l10n();

  for (const link of document.querySelectorAll(selector)) {
    let url;
    try {
      url = new URL(link.href);
    } catch {
      continue;
    }

    // only decks of this project get mode links, progress, and navigation
    const deck = findDeck(url);
    if (!deck) continue;

    // tooltip for deck link
    link.title = link.ariaLabel = labels.slideMode;

    // setup icon container
    let container = link.closest(".icons");
    if (!container) {
      container = document.createElement("div");
      container.classList.add("icons");
      if (insert === "replace") link.replaceWith(container);
      else if (insert === "before") link.before(container);
      else link.after(container);
    }
    container.prepend(link);

    // tooltip for icon container
    const title = deck.title + (deck.subtitle ? " - " + deck.subtitle : "");
    container.title = container.ariaLabel = labels.openDeck(title);

    setupModeLinks(container, url);
    setupProgressIndicator(container, url);
    setupKeyboardNavigation(container);
  }
}

// Progress indicator, reads the percentage the decker plugin stores
function setupProgressIndicator(container, url) {
  if (!hasStorage()) return;
  if (!Decker.meta.index?.progress) return;

  const progress = document.createElement("span");
  progress.classList.add("progress");
  progress.setAttribute("role", "button");
  progress.key = url.pathname + "-percentage";

  // percent < 0: deck not opened yet
  progress.setValue = function (percent) {
    const labels = l10n();
    this.dataset.value = percent;
    this.style.setProperty("--progress", `${percent}%`);
    this.title = percent < 0 ? labels.progressNew : labels.progress(percent);
  };

  progress.update = function () {
    let percent = Number(storageGet(this.key) ?? -1);
    if (!Number.isFinite(percent) || percent > 100) percent = 0;
    this.setValue(percent);
  };

  // toggles between 100% and 0%; a new deck goes to 0% (no longer "new")
  progress.toggle = function () {
    const value = Number(this.dataset.value);
    const percent = value < 0 || value === 100 ? 0 : 100;
    this.setValue(percent);
    storageSet(this.key, percent);
  };

  progress.onclick = function () {
    this.toggle();
  };
  progress.onkeyup = function (event) {
    if (event.key === "Enter") {
      this.toggle();
      event.preventDefault();
      event.stopPropagation();
    }
  };

  progress.update();
  container.appendChild(progress);
}

function updateProgressIndicators() {
  document.querySelectorAll(".progress").forEach((progress) => {
    progress.update?.();
  });
}

// update when returning to this tab, and live while a deck is open in another
document.addEventListener("visibilitychange", () => {
  if (!document.hidden) updateProgressIndicators();
});
window.addEventListener("storage", (event) => {
  if (event.key === null || event.key.endsWith("-percentage"))
    updateProgressIndicators();
});

/* Index Pages should be small enough that loading all sources at once
 * instead of loading with an intersection observer should be feasible.
 */
function loadSources() {
  const sources = document.querySelectorAll("[data-src]");
  for (const source of sources) {
    source.setAttribute("src", source.getAttribute("data-src"));
  }
}
