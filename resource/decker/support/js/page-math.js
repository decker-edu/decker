import { startMathJax } from "./mathjax.js";

function enableTypesetDetails() {
  window.MathJax.config.options.skipHtmlTags = null;
  window.MathJax.startup.getComponents();
  const details = document.body.querySelectorAll("details");
  for (let detail of details) {
    detail.addEventListener("toggle", async () => {
      if (detail.open) {
        try {
          await window.MathJax.typesetPromise([detail]);
        } catch (error) {
          console.error(error);
        }
      }
    });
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
