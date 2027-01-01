/*!
 * Handles finding a text string anywhere in the slides and showing the
 * next occurrence to the user by navigating to that slide and highlighting it.
 * @author Jon Snyder <snyder.jon@gmail.com>, February 2013
 *
 * Original hilitor code by Chirp Internet: www.chirp.com.au
 * Please acknowledge use of this code by including this header.
 * 2/2013 jon: modified regex to display any match, not restricted to word boundaries.
 *
 * Several adjustments for Decker, some bug fixes, and port to CustomHighlights API
 * by Sebastian Hauer and Mario Botsch
 */

const lang_de = {
  search: "Suche ...",
  searchinslides: "In den Folien suchen",
  prevResult: "Vorherige Übereinstimmung",
  nextResult: "Nächste Übereinstimmung",
  close: "Suchdialog schließen",
  searchinputfield:
    "In den Folien suchen. Eingabe drücken, um Suche zu starten.",
  match: "Treffer",
  of: "von",
  matches: "Treffer",
  noMatches: "Keine Treffer",
  shortcut: "Suche",
};

const lang_en = {
  search: "Search ...",
  searchinslides: "Search in slides",
  prevResult: "Previous match",
  nextResult: "Next match",
  close: "Close search dialog",
  searchinputfield: "Search in slides",
  match: "Match",
  of: "of",
  matches: "matches",
  noMatches: "No matches",
  shortcut: "Search",
};

const l10n = Decker.uiLanguage() === "de" ? lang_de : lang_en;

// names of the CSS highlights for all matches and for the current one
// (styled in deck.css)
const HIGHLIGHT = "search-plugin-highlight";
const HIGHLIGHT_CURRENT = "search-plugin-current";

// pause in typing (ms) after which the input is searched
const SEARCH_DELAY = 300;

// order of slide positions { h, v }
function compareSlides(a, b) {
  return a.h - b.h || (a.v ?? 0) - (b.v ?? 0);
}

// text that is not shown on the slide: not searched
const HIDDEN_TEXT =
  "aside.notes, script, style, template, .sr-only, .fa-sr-only, mjx-assistive-mml";

// escape characters with special meaning in regular expressions
function escapeRegExp(string) {
  return string.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
}

// the input as a phrase: case-insensitive, any whitespace between words
function searchRegExp(input) {
  const words = input.split(/\s+/).map(escapeRegExp);
  return new RegExp(words.join("\\s+"), "giu");
}

// index of the fragment that has to be shown for a node to be visible
// (the largest one of the fragments it is in), undefined if none
function fragmentIndex(node, slide) {
  let index;
  for (let el = node.parentElement; el && el !== slide; el = el.parentElement) {
    if (el.classList.contains("fragment") && el.dataset.fragmentIndex) {
      index = Math.max(index ?? -1, Number(el.dataset.fragmentIndex));
    }
  }
  return index;
}

const Plugin = () => {
  let deck;

  let searchElement;
  let searchInput;
  let searchPrev;
  let searchNext;
  let searchClose;
  let amountSpan;
  let amountLabel;

  // matches in slide order: { h, v, f, range }, f: fragment to show
  // (undefined: none), range: the matching text
  let matches = null;
  // index of the current match (-1: none, e.g. after navigating elsewhere)
  let current = -1;
  // input of the current search (null: no search)
  let searchString = null;
  // pending search while typing
  let searchTimer;

  function createDialog() {
    searchElement = document.createElement("div");
    searchElement.id = "searchbox";
    searchElement.innerHTML = `<div>
      <label id="searchinputlabel" for="searchinput">${l10n.searchinslides}</label>
      <div role="search" id="searchrow">
        <i class="fa-button fas fa-search"></i>
        <input type="search" id="searchinput">
        <span id="searchamount">0 / 0</span>
        <span id="searchlabel" aria-live="polite">${l10n.noMatches}</span>
        <button id="searchprev" class="fas fa-chevron-up" title="${l10n.prevResult}" aria-label="${l10n.prevResult}"></button>
        <button id="searchnext" class="fas fa-chevron-down" title="${l10n.nextResult}" aria-label="${l10n.nextResult}"></button>
        <button id="searchclose" class="fas fa-xmark" title="${l10n.close}" aria-label="${l10n.close}"></button>
      </div>
    </div>`;

    searchInput = searchElement.querySelector("#searchinput");
    searchInput.placeholder = l10n.search;

    searchPrev = searchElement.querySelector("#searchprev");
    searchPrev.addEventListener("click", () => {
      if (!searchPrev.hasAttribute("aria-disabled")) previousResult();
    });

    searchNext = searchElement.querySelector("#searchnext");
    searchNext.addEventListener("click", () => {
      if (!searchNext.hasAttribute("aria-disabled")) nextResult();
    });

    searchClose = searchElement.querySelector("#searchclose");
    searchClose.addEventListener("click", closeSearch);

    amountSpan = searchElement.querySelector("#searchamount");
    amountLabel = searchElement.querySelector("#searchlabel");

    if (!deck.hasPlugin("ui-anchors")) {
      console.error("no decker ui anchor plugin loaded");
    } else {
      deck.getPlugin("ui-anchors").placeButton(searchElement, "TOP_LEFT");
    }

    // any change of the input (typing, pasting, clear button):
    // search after a pause in typing, clear right away if empty
    searchInput.addEventListener("input", () => {
      clearTimeout(searchTimer);
      const input = searchInput.value.trim();
      if (input === "") clearSearch();
      else if (input !== searchString) {
        searchTimer = setTimeout(() => startSearch(input), SEARCH_DELAY);
      }
    });

    // Enter: search now (if changed), otherwise next result;
    // Shift+Enter: previous result
    searchInput.addEventListener("keydown", (event) => {
      if (event.key !== "Enter" || event.isComposing) return;
      event.preventDefault();
      const input = searchInput.value.trim();
      if (input !== searchString) startSearch(input);
      else if (event.shiftKey) previousResult();
      else nextResult();
    });

    // Escape closes the dialog (also with focus on its buttons,
    // where Reveal would otherwise toggle the overview)
    searchElement.addEventListener("keydown", (event) => {
      if (event.key === "Escape") {
        event.preventDefault();
        event.stopPropagation();
        closeSearch();
      }
    });

    closeSearch();
  }

  function openSearch() {
    if (!searchElement) createDialog();
    searchElement.style.display = "flex";
    searchInput.focus();
    searchInput.select();
  }

  function closeSearch() {
    if (!searchElement) createDialog();
    // keep the focus on the page, not on the hidden dialog
    if (searchElement.contains(document.activeElement)) {
      document.activeElement.blur();
    }
    searchElement.style.display = "none";
    clearSearch();
  }

  function toggleSearch() {
    if (!searchElement) createDialog();
    if (searchElement.style.display !== "flex") {
      openSearch();
    } else {
      closeSearch();
    }
  }

  /**
   * Update text of labels when no matches were found and disable the next and prev buttons.
   */
  function setLabelToNoMatches() {
    disableButtons();
    amountSpan.innerText = `0 / 0`;
    amountLabel.innerText = `${l10n.noMatches}`;
  }

  /**
   * Update labels and the highlight of the current match, which is dropped
   * when navigating to another slide; enable next and prev buttons.
   */
  function updateCurrent() {
    if (!matches?.length) return;
    const n = matches.length;
    if (current >= 0 && compareSlides(matches[current], deck.getIndices())) {
      current = -1;
    }

    if (current >= 0) {
      const highlight = new Highlight(matches[current].range);
      highlight.priority = 1;
      CSS.highlights.set(HIGHLIGHT_CURRENT, highlight);
      amountSpan.innerText = `${current + 1} / ${n}`;
      amountLabel.innerText = `${l10n.match} ${current + 1} ${l10n.of} ${n}`;
    } else {
      CSS.highlights.delete(HIGHLIGHT_CURRENT);
      amountSpan.innerText = `– / ${n}`;
      amountLabel.innerText = `${n} ${l10n.matches}`;
    }
    enableButtons();
  }

  function disableButtons() {
    searchPrev.setAttribute("aria-disabled", "true");
    searchNext.setAttribute("aria-disabled", "true");
  }

  function enableButtons() {
    searchPrev.removeAttribute("aria-disabled");
    searchNext.removeAttribute("aria-disabled");
  }

  // make match i the current one: go to its slide and show its fragment
  // (on the same slide, fragments already shown stay visible)
  function showMatch(i) {
    current = i;
    const { h, v, f } = matches[i];
    const here = deck.getIndices();
    const fragment =
      compareSlides(matches[i], here) === 0 && here.f !== undefined
        ? Math.max(f ?? -1, here.f)
        : f;
    deck.slide(h, v, fragment);
    updateCurrent();
  }

  // next match: after the current one, or the first one from the
  // current slide on (wraps around)
  function nextResult() {
    if (!matches?.length) return setLabelToNoMatches();
    const here = deck.getIndices();
    const i =
      current >= 0
        ? current + 1
        : matches.findIndex((m) => compareSlides(m, here) >= 0);
    showMatch(i < 0 || i >= matches.length ? 0 : i);
  }

  // previous match: before the current one, or the last one up to the
  // current slide (wraps around)
  function previousResult() {
    if (!matches?.length) return setLabelToNoMatches();
    const here = deck.getIndices();
    const i =
      current >= 0
        ? current - 1
        : matches.findLastIndex((m) => compareSlides(m, here) <= 0);
    showMatch(i < 0 ? matches.length - 1 : i);
  }

  // search the input, go to the first match from the current slide on
  function startSearch(input) {
    clearSearch();
    if (input === "") return;
    doSearch(input);
    searchString = input;
    nextResult();
  }

  function clearSearch() {
    clearTimeout(searchTimer);
    CSS.highlights.delete(HIGHLIGHT);
    CSS.highlights.delete(HIGHLIGHT_CURRENT);
    setLabelToNoMatches();
    matches = null;
    current = -1;
    searchString = null;
  }

  function doSearch(input) {
    if (!input) return;

    // clear previous search results
    CSS.highlights.delete(HIGHLIGHT);
    CSS.highlights.delete(HIGHLIGHT_CURRENT);
    matches = [];
    current = -1;
    const regex = searchRegExp(input);

    // traverse the visible text nodes in slides container
    const highlights = new Highlight();
    const slides = deck.getSlidesElement();
    const treeWalker = document.createTreeWalker(slides, NodeFilter.SHOW_TEXT, {
      acceptNode: (node) =>
        node.parentElement?.closest(HIDDEN_TEXT)
          ? NodeFilter.FILTER_REJECT
          : NodeFilter.FILTER_ACCEPT,
    });
    for (let node = treeWalker.nextNode(); node; node = treeWalker.nextNode()) {
      const slide = node.parentElement.closest("section");
      if (!slide) continue;

      const { h, v } = deck.getIndices(slide);
      const f = fragmentIndex(node, slide);
      for (const match of node.textContent.matchAll(regex)) {
        const range = new Range();
        range.setStart(node, match.index);
        range.setEnd(node, match.index + match[0].length);
        highlights.add(range);
        matches.push({ h, v, f, range });
      }
    }

    // highlight the found ranges; matches in slide order, for navigation
    // (stable sort: on each slide in document order)
    CSS.highlights.set(HIGHLIGHT, highlights);
    matches.sort(compareSlides);
  }

  return {
    id: "search",

    init: (reveal) => {
      deck = reveal;

      deck.registerKeyboardShortcut("CTRL + F", l10n.shortcut);
      // keep the labels and the current match up to date
      deck.on("slidechanged", updateCurrent);
      // Ctrl/Cmd+F opens the search, or focuses it if already open
      // (toLowerCase: also with Caps Lock)
      document.addEventListener("keydown", (event) => {
        if (
          event.key.toLowerCase() === "f" &&
          (event.ctrlKey || event.metaKey) &&
          !event.altKey
        ) {
          // If Handout Mode is active do a normal document search
          if (deck.getPlugin("handout")?.isActive()) return;
          event.preventDefault();
          openSearch();
        }
      });
    },

    open: openSearch,
    toggle: toggleSearch,
  };
};

export default Plugin;
