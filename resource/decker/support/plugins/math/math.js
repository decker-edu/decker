/**
 * A plugin which enables rendering of math equations inside
 * of reveal.js slides. Essentially a thin wrapper for MathJax.
 *
 * @author Hakim El Hattab
 * @author Mario Botsch
 * @author Sebastian Hauer
 *
 * Initial version by Hakim El Hattab.
 * Modifications by Decker team:
 * - upgrade to MathJax v4 (configuration and CSS in js/mathjax.js)
 * - typeset all math once at startup, not on each slide change
 * - local SVG font cache, since a global one doesn't work in speaker notes
 * - Reveal waits for typesetting to finish (e.g. before PDF print)
 * - inject class=fragment to incrementally show multi-line equations
 *   (if the MathJax element is enclosed in div.math-incremental)
 * - define LaTeX macro \fragment{...} to show equations part-by-part
 */

import { startMathJax } from "../../js/mathjax.js";

function incrementalDocument(doc) {
  for (const item of doc.math) {
    incrementalItem(item, doc);
  }
}

function markVisible(elem, visible) {
  elem.classList.toggle("visible", visible);
}

function syncLabel(row, label) {
  markVisible(label, row.classList.contains("visible"));
  label.classList.toggle(
    "current-fragment",
    row.classList.contains("current-fragment")
  );
}

// in handouts and a11y mode, all rows are shown right away
function showAll() {
  const html = document.documentElement.classList;
  return html.contains("handout") || html.contains("a11y");
}

function addFragment(row) {
  row.classList.add("fragment");
  if (showAll()) row.classList.add("visible");
}

// MathJax moves the label cell of each mlabeledtr, in row order, into a
// [data-labels] group (svg for top-level tables, g for nested ones)
function addIncrementalLabels(table, rows) {
  const labels = ownElements(table, '[data-labels] g[data-mml-node="mtd"]');
  labels.forEach((label, index) => {
    const row = rows[index];
    if (!row) return;

    label.classList.add("math-incremental-label");
    if (showAll()) {
      label.classList.add("visible");
      return;
    }

    // the row's observer (see trackRow) keeps the label in sync
    row.deckerLabel = label;
    syncLabel(row, label);
  });
}

// Reveal's fragment state of a row. MathJax keeps the MathItem but replaces
// its DOM when re-rendering (e.g. when the a11y plugin toggles enrichment),
// so the state is stored on the item and restored on the new rows.
function getRowState(row) {
  return {
    visible: row.classList.contains("visible"),
    current: row.classList.contains("current-fragment"),
    index: row.getAttribute("data-fragment-index")
  };
}

function setRowState(row, state) {
  if (!state) return;
  if (state.visible) row.classList.add("visible");
  row.classList.toggle("current-fragment", state.current);
  if (state.index !== null)
    row.setAttribute("data-fragment-index", state.index);
}

function trackRow(row, item, i) {
  item.deckerRowState[i] = getRowState(row);
  if (row.deckerObserver) return;
  row.deckerObserver = new MutationObserver(() => {
    // rows replaced by a re-render must not overwrite the new rows' state
    if (row.isConnected) item.deckerRowState[i] = getRowState(row);
    if (row.deckerLabel) syncLabel(row, row.deckerLabel);
  });
  row.deckerObserver.observe(row, {
    attributes: true,
    attributeFilter: ["class", "data-fragment-index"]
  });
}

function incrementalItem(item) {
  const root = item.typesetRoot;
  if (!root?.closest(".math-incremental")) return;

  // querySelector returns the first match in document order, and a table
  // always precedes any table nested inside it, so this is the outermost one
  let table = root.querySelector('g[data-mml-node="mtable"]');
  if (!table) return;
  let rows = tableRows(table);

  // a numbered equation wraps its content in a one-row table: for e.g.
  // aligned or split inside, reveal the rows of the inner table instead
  while (rows.length === 1) {
    const inner = rows[0].querySelector('g[data-mml-node="mtable"]');
    if (!inner) break;
    table = inner;
    rows = tableRows(table);
  }

  const saved = item.deckerRowState ?? [];
  item.deckerRowState = [];
  rows.forEach((row, i) => {
    addFragment(row);
    setRowState(row, saved[i]);
    trackRow(row, item, i);
  });

  const labeledRows = rows.filter(
    (row) => row.dataset.mmlNode === "mlabeledtr"
  );
  addIncrementalLabels(table, labeledRows);
}

// only the table's own rows, never rows of nested matrices
// (rows of labeled tables are wrapped in svg[data-table], so no :scope >)
function tableRows(table) {
  return ownElements(
    table,
    'g[data-mml-node="mtr"], g[data-mml-node="mlabeledtr"]'
  );
}

// elements matching selector whose nearest enclosing mtable is table
function ownElements(table, selector) {
  return [...table.querySelectorAll(selector)].filter(
    (elem) => elem.parentElement.closest('g[data-mml-node="mtable"]') === table
  );
}

/*
 * Remove fragment classes (from \fragment{...}) from the hidden assistive
 * MathML, so Reveal does not count them as fragments.
 */
function fixAssistiveMMLDocument(doc) {
  for (const item of doc.math) {
    fixAssistiveMMLItem(item, doc);
  }
}

function fixAssistiveMMLItem(item, doc) {
  const root = item.typesetRoot;
  if (!root) return;
  for (const elem of root.querySelectorAll("mjx-assistive-mml .fragment")) {
    elem.classList.remove("fragment");
  }
}

const Plugin = {
  id: "math",

  /* Reveal waits for the returned promise, i.e. until all math is typeset.
   * It always resolves, even if MathJax fails, so the deck still starts. */
  init: () =>
    startMathJax({
      renderActions: {
        incremental: [1000, incrementalDocument, incrementalItem, false],
        fixmml: [1001, fixAssistiveMMLDocument, fixAssistiveMMLItem, false]
      }
    })
};

export default Plugin;
