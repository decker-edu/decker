import { startMathJax } from "./mathjax.js";

// Typeset a <details> block the first time it is opened. The class
// mathjax_process makes MathJax process the block despite skipHtmlTags
// (nested <details> stay skipped until they are opened themselves).
// Unlike rebuilding MathJax's components, this keeps equation numbers
// and labels. Typeset calls are queued, as MathJax requires.
function enableTypesetDetails() {
  let queue = Promise.resolve();
  for (const detail of document.body.querySelectorAll("details")) {
    const typeset = () => {
      if (!detail.open) return;
      detail.removeEventListener("toggle", typeset);
      detail.classList.add("mathjax_process");
      queue = queue
        .then(() => window.MathJax.typesetPromise([detail]))
        .catch(console.error);
    };
    detail.addEventListener("toggle", typeset);
    typeset(); // blocks that are open from the start
  }
}

export function init() {
  window.addEventListener("load", async () => {
    window.dispatchEvent(new Event("mathjax-pre"));

    // Pages may hide many equations in <details>: skip them at startup and
    // typeset each one when it is opened (see enableTypesetDetails).
    // Decks typeset <details> right away.
    const ok = await startMathJax({ skipHtmlTags: { "[+]": ["details"] } });
    if (ok) enableTypesetDetails();

    window.dispatchEvent(new Event("mathjax-post"));
  });
}

init();
