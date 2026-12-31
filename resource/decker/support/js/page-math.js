import { injectMathJaxCSS, configureMathJax, loadMathJax } from "./mathjax.js";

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
  window.addEventListener("load", () => {
    injectMathJaxCSS();
    configureMathJax();

    window.MathJax.startup.ready = () => {
      const preEvent = new Event("mathjax-pre");
      window.dispatchEvent(preEvent);

      const startTime = Date.now();
      console.log("mathjax: start");

      MathJax.startup.defaultReady();
      MathJax.startup.promise.then(() => {
        enableTypesetDetails();

        const endTime = Date.now();
        const timeTaken = endTime - startTime;
        console.log(`mathjax: done (took ${timeTaken} ms)`);

        const postEvent = new Event("mathjax-post");
        window.dispatchEvent(postEvent);
      });
    };
    // Pages may hide many equations in <details>: skip them at startup and
    // typeset each one when it is opened (see enableTypesetDetails).
    // Decks typeset <details> right away.
    window.MathJax.options.skipHtmlTags = { "[+]": ["details"] };

    loadMathJax().catch(console.error);
  });
}

init();
