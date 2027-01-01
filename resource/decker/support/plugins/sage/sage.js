// localized labels
const LABELS = {
  en: { evaluate: "Evaluate", title: "Interactive demo with SageMath" },
  de: { evaluate: "Auswerten", title: "Interaktive Demo mit SageMath" },
};
const l10n = LABELS[Decker.uiLanguage()] ?? LABELS.en;

/*
 * Convert HTML code containing SAGE cells into a blob URL
 * containing the whole SAGE page (HTML, CSS, JS)
 */
function build_sage_url(html) {
  const source = String.raw`<!DOCTYPE html>
<html>
  <head>
    <meta http-equiv="content-type" content="text/html; charset=UTF-8">
    <meta charset="UTF-8">
  </head>
  <body>
  <style>
    html,body {
        background-color: white;
        border:           0px;
        padding:          0px;
        margin:           0px;
        overflow-x:       hidden;
        overflow-y:       auto;
        width:            100vw;
        height:           100vh;
        font-size:        24px;
    }
    body {
        padding:    10px;
        box-sizing: border-box;
    }
    body > .media > figure {
      margin: 0;
    }
    .sagecell {
        font-size: 20px;
    }
    button.sagecell_evalButton {
        font-size:     20px;
        margin-bottom: 30px;
        outline:       none;
    }
    .sagecell .CodeMirror-scroll {
        max-height: 100em !important;
    }
    /* code as plain text until SageMathCell replaces it by its editor */
    div.compute:not(.sagecell) {
        visibility: hidden;
    }
    </style>
    <script src="https://sagecell.sagemath.org/static/embedded_sagecell.js"></script>
    <script>
    sagecell.makeSagecell({ inputLocation: 'div.compute.sage',
                            evalButtonText: '${l10n.evaluate}',
                            linked: true,
                            languages: ['sage', 'python', 'r', 'octave'],
                            hide: ['fullScreen'] });
    sagecell.makeSagecell({ inputLocation: 'div.compute.python',
                            evalButtonText: '${l10n.evaluate}',
                            linked: true,
                            languages: ['python', 'sage', 'r', 'octave'],
                            hide: ['fullScreen'] });
    sagecell.makeSagecell({ inputLocation: 'div.compute.rr',
                            evalButtonText: '${l10n.evaluate}',
                            linked: true,
                            languages: ['r', 'sage', 'python', 'octave'],
                            hide: ['fullScreen'] });
    sagecell.makeSagecell({ inputLocation: 'div.compute.octave',
                            evalButtonText: '${l10n.evaluate}',
                            linked: true,
                            languages: ['octave', 'sage', 'python', 'r'],
                            hide: ['fullScreen'] });
    </script>
${html}
</body>
</html>
`;
  const blob = new Blob([source], { type: "text/html" });
  return URL.createObjectURL(blob);
}

/*
 * Change <pre><code> blocks into <div> blocks with the code as text, as
 * expected by SageMathCell (which reads the div's text if it has no
 * <script> child; unlike a <script>, the serialized text is escaped, such
 * that code containing "</script>" does not break the page).
 * Then move SAGE cells to an iframe using blob URLs.
 */
function prepareSAGE() {
  for (let sageCell of document.querySelectorAll("div.sageCell")) {
    // don't know why this is necessary, but otherwise
    // MathJax rendering in SAGE cells does not work properly.
    for (let e of sageCell.querySelectorAll(".math")) {
      e.classList.remove("math");
    }

    // replace <pre><code> by <div>.compute with the code as text
    // (textContent: the code itself, without highlighting markup)
    for (let code of sageCell.querySelectorAll("pre>code")) {
      let pre = code.parentElement;

      let div = document.createElement("div");
      div.className = pre.className;
      div.classList.add("compute");
      div.textContent = code.textContent;

      pre.replaceWith(div);
    }

    // construct blob URL for whole SAGE page
    let url = build_sage_url(sageCell.innerHTML);

    // construct iframe with the blob URL as data-src, such that
    // it be lazy-loaded by Reveal (no sandbox: the blob URL has the deck's
    // origin, and SageMathCell needs scripts, so it could not restrict anything)
    let iframe = document.createElement("iframe");
    iframe.title = l10n.title;
    iframe.setAttribute("data-src", url);

    // construct enclosing div.media and figure
    let media = document.createElement("div");
    media.classList.add("media");
    let figure = document.createElement("figure");
    figure.classList.add("iframe");
    if (sageCell.classList.contains("print")) figure.classList.add("print");
    figure.style.width =
      sageCell.getAttribute("width") || sageCell.style.width || "100%";
    figure.style.height =
      sageCell.getAttribute("height") || sageCell.style.height || "500px";
    figure.appendChild(iframe);
    media.appendChild(figure);

    // don't need original sageCell anymore
    sageCell.replaceWith(media);
  }
}

const Plugin = {
  id: "sage",
  init: () => prepareSAGE(),
};

export default Plugin;
