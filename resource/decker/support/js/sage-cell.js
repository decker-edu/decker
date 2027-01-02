/*
 * Setup of the pages of Sage cells (see Sage.hs), loaded as a classic script
 * before Decker's MathJax and embedded_sagecell.js.
 *
 * - Fonts: the page uses the fonts of the slide or page it is embedded in.
 * - MathJax: SageMathCell only loads its own MathJax (from a CDN) if
 *   window.MathJax is undefined, so it uses Decker's MathJax, with the deck's
 *   math settings (font, scale, macros) from the JSON element #sage-math.
 */

// Copies the fonts of the embedding document: its @font-face rules (with
// URLs resolved against their style sheets) and the font families of text and
// code around the iframe. Does nothing if the page is not embedded, or
// embedded in a page of another origin.
(function inheritFonts() {
  let frame, embedding;
  try {
    frame = window.frameElement;
    embedding = frame?.ownerDocument;
  } catch {
    return;
  }
  if (!frame || !embedding) return;

  const fontFaces = [];
  const collect = (rules, base) => {
    for (const rule of rules) {
      if (rule instanceof embedding.defaultView.CSSImportRule && rule.styleSheet) {
        collect(safeRules(rule.styleSheet), rule.styleSheet.href || base);
      } else if (rule instanceof embedding.defaultView.CSSFontFaceRule) {
        fontFaces.push(
          rule.cssText.replace(
            /url\(\s*(['"]?)([^'")]+)\1\s*\)/g,
            (_, quote, url) => `url("${new URL(url, base).href}")`
          )
        );
      }
    }
  };
  // rules of style sheets from other origins are not readable
  const safeRules = (sheet) => {
    try {
      return sheet.cssRules;
    } catch {
      return [];
    }
  };
  for (const sheet of embedding.styleSheets) {
    collect(safeRules(sheet), sheet.href || embedding.baseURI);
  }

  // fonts of text and code at the place of the iframe
  const text = embedding.defaultView.getComputedStyle(frame);
  const probe = embedding.createElement("code");
  frame.parentElement.append(probe);
  const code = embedding.defaultView.getComputedStyle(probe);
  const codeFont = code.fontFamily;
  const codeWeight = code.fontWeight;
  probe.remove();

  const style = document.createElement("style");
  style.textContent = `
    ${fontFaces.join("\n")}
    body,
    .sagecell button,
    .sagecell .ui-widget,
    .sagecell .ui-widget button,
    .sagecell .ui-widget select {
      font-family: ${text.fontFamily};
      font-weight: ${text.fontWeight};
    }
    div.compute,
    .sagecell .CodeMirror,
    .sagecell .sagecell_output pre {
      font-family: ${codeFont};
      font-weight: ${codeWeight};
    }`;
  document.head.append(style);
})();

(function configureMathJax() {
  const options = JSON.parse(
    document.getElementById("sage-math")?.textContent || "{}"
  );
  const fonts = new URL("../vendor/mathjax-fonts", document.currentScript.src);

  // \fragment{...} only makes sense on slides, show its content
  const macros = Object.assign({ fragment: ["#1", 1] }, options.macros);

  window.MathJax = {
    loader: {
      load: ["[tex]/action", "[tex]/color"],
      paths: { fonts: fonts.href },
    },
    svg: { fontCache: "local" },
    output: {
      font: "mathjax-" + (options.font || "newcm"),
      scale: options.scale || 1.0,
      mtextInheritFont: true,
      merrorInheritFont: true,
      linebreaks: { inline: options.linebreaks ?? true },
    },
    tex: {
      tags: "ams",
      packages: { "[+]": ["action", "color"] },
      macros,
      inlineMath: { "[+]": [["$", "$"]] },
    },
    options: {
      // the code is typeset by SageMathCell's editor, not by MathJax
      ignoreHtmlClass: "mathjax_ignore|compute|sagecell_input",
      enableMenu: false,
      enableExplorer: false,
      menuOptions: {
        settings: {
          enrich: false,
          collapsible: false,
          speech: false,
          braille: false,
          assistiveMml: false,
        },
      },
      a11y: { speech: false, braille: false },
      renderActions: {
        // Sage outputs formulas (e.g. of show()) as <script type="math/tex">,
        // as in SageMathCell's own configuration
        find_script_mathtex: [
          10,
          function (doc) {
            for (const node of document.querySelectorAll('script[type^="math/tex"]')) {
              const display = !!node.type.match(/; *mode=display/);
              const math = new doc.options.MathItem(node.textContent, doc.inputJax[0], display);
              const text = document.createTextNode("");
              node.parentNode.replaceChild(text, node);
              math.start = { node: text, delim: "", n: 0 };
              math.end = { node: text, delim: "", n: 0 };
              doc.math.push(math);
            }
          },
          "",
        ],
      },
    },
  };
})();
