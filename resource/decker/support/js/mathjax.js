/*
 * Inject CSS rules that
 *  - make SVG equations automatically shrink down to fit the enclosing container,
 *  - remove pointer events from the equation parts, such that zoom plugin works on equations,
 *  - adjust colors of the math explorer's highlighting.
 */
function injectMathJaxCSS() {
  const style = document.createElement("style");
  style.textContent = String.raw`
    /* fit equation into container (disable for tables) */
    mjx-container > svg:not(table mjx-container > svg) {
        object-fit: contain;
        max-width: 100%;
    }

    /* don't (dbl)click/zoom SVG interiors */
    mjx-container > svg * {
        pointer-events: none;
    }

    /* new MathJax put display equations into span */
    span.math.display { 
      display: block; 
    }

    /* eqn refs have to be clickable */
    mjx-container > svg a, 
    mjx-container > svg a * {
        pointer-events: all;
    }

    /* adjust color for focus highlighting */
    mjx-container rect[sre-highlighter-added="true"] {
      fill: rgb(from var(--focus-color) r g b / 20%) !important;
      stroke: var(--focus-color) !important;
      & ~ g {
        fill: var(--foreground-color);
      }
    }

    /* adjust color of help icon */
    mjx-help {
      & circle {
        fill: rgb(from var(--focus-color) r g b / 20%) !important;
        stroke: var(--focus-color);
      }
      & line {
        fill: var(--foreground-color);
        stroke: var(--foreground-color);
      }
    }

    mjx-help-background {
        z-index: 128;
    }

    g.math-incremental-label:not(.visible) {
      opacity: 0;
    }
    `;
  document.head.append(style);
}

// languages supported by MathJax's speech rule engine (vendor/mathjax/sre/mathmaps)
const SPEECH_LOCALES = ["af", "ca", "da", "de", "en", "es", "fr", "hi", "it", "ko", "nb", "nn", "sv"];

function configureMathJax() {
  // get mathjax config
  const options = Decker?.meta?.math ?? {};
  if (!Decker?.meta?.math)
    console.error("MathJax not configured. Should not happen.");

  // is initial a11y mode requested?
  const a11y = /a11y/i.test(window.location.search);

  // Speech reads slide content, so follow the deck's language (also used for
  // <html lang> and thus the screen reader's voice), else the browser's.
  const language = (Decker?.meta?.lang || Decker.uiLanguage()).split("-")[0].toLowerCase();

  // user-defined macros + \fragment{...} funtion
  let macros = { fragment: ["\\class{fragment}{#1}", 1] };
  if (options.macros) {
    macros = Object.assign(macros, options.macros);
  }

  // MathJax configuration
  window.MathJax = {
    loader: {
      load: ["[tex]/action", "[tex]/color"],
      paths: {
        fonts: Decker.meta.supportPath + "/vendor/mathjax-fonts/"
      }
    },
    startup: {
      ready: () => {
        console.error("override mathjax startup");
      }
    },
    svg: {
      fontCache: "local" // or 'global' or 'none'
    },
    output: {
      font: "mathjax-" + (options.font || "newcm"),
      scale: options.scale || 1.0, // global scaling factor for all expressions
      mtextInheritFont: true, // true to make mtext elements use surrounding font
      merrorInheritFont: true, // true to make merror text use surrounding font
      linebreaks: {
        // whether to use linebreaks for inline equations
        inline: options.linebreaks ?? true
      }
    },
    tex: {
      tags: "ams",
      packages: { "[+]": ["action", "color"] },
      macros: macros,
      inlineMath: { "[+]": [["$", "$"]] }
    },
    options: {
      enableMenu: a11y,
      enableExplorer: a11y,
      menuOptions: {
        settings: {
          enrich: a11y, // true to enable semantic-enrichment
          collapsible: false, // true to enable collapsible math
          speech: false, // off even with ?a11y: voice equations only once the user enables speech
          braille: a11y, // true to enable Braille generation
          assistiveMml: false // true if hidden assistive MathML should be generated for screen readers
        }
      },
      a11y: {
        speech: false, // see menuOptions.settings.speech
        braille: a11y // true to enable Braille generation
      },
      sre: {
        locale: SPEECH_LOCALES.includes(language) ? language : "en"
      }
    }
  };
}

// Returns a promise that resolves when the MathJax script is loaded
// and rejects if it fails to load.
function loadMathJax() {
  const mathjax = Decker.meta.supportPath + "/vendor/mathjax/";
  const url = mathjax + `tex-svg-nofont.js`;
  return new Promise((resolve, reject) => {
    const script = document.createElement("script");
    script.src = url;
    script.onload = resolve;
    script.onerror = () => reject(new Error(`Failed to load MathJax from ${url}`));
    document.head.appendChild(script);
  });
}

// Start MathJax: inject CSS, configure, load, and typeset the page.
// extraOptions are merged into MathJax.options (e.g. renderActions,
// skipHtmlTags). Resolves to true on success, false on failure; never
// rejects, so callers (e.g. Reveal waiting for plugins) cannot hang.
export function startMathJax(extraOptions = {}) {
  const t0 = performance.now();
  injectMathJaxCSS();
  configureMathJax();
  Object.assign(window.MathJax.options, extraOptions);

  return new Promise((resolve) => {
    const fail = (msg) => (error) => {
      console.error(msg, error);
      resolve(false);
    };
    window.MathJax.startup.ready = () => {
      const t1 = performance.now();
      try {
        MathJax.startup.defaultReady();
      } catch (error) {
        return fail("MathJax startup failed:")(error);
      }
      MathJax.startup.promise.then(() => {
        const t2 = performance.now();
        console.log(
          `MathJax: loaded in ${Math.round(t1 - t0)} ms, ` +
            `typeset in ${Math.round(t2 - t1)} ms`
        );
        resolve(true);
      }, fail("MathJax typesetting failed:"));
    };
    loadMathJax().catch(fail("MathJax loading failed:"));
  });
}

// Switch MathJax's accessibility features at runtime: menu, semantic
// enrichment and braille, as with ?a11y at startup. Speech is deliberately
// not switched on, so equations are only voiced once the user enables speech.
// Setting the menu's variables keeps settings and menu checkboxes in sync.
export function setMathA11y(on) {
  const doc = window.MathJax?.startup?.document;
  const menu = doc?.menu;
  if (!menu) return; // MathJax not loaded (yet), or failed
  doc.options.enableMenu = on;
  const pool = menu.menu.pool;
  // set braille without re-rendering, the enrich switch re-renders once
  menu.noRerender(() => pool.lookup("braille")?.setValue(on));
  pool.lookup("enrich")?.setValue(on);
}
