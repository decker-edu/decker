// Makes links to other project content work in printed documents.
//
// When a document is printed (`?print-pdf`, which `decker pdf` and `decker
// page-pdf` use, or the browser's print dialog), relative links are made
// absolute and links to decks and pages point to their PDF versions. Chrome
// writes link URLs as absolute URLs into the PDF anyway, but relative to the
// URL the document was loaded from. For `decker pdf` that is a temporary local
// server, so the meta data value `publish.base-url` (the URL `public/` is
// published at) is used instead, if it is set.

export { installPdfLinks };

const pdfVersions = [
  ["-deck.html", "-deck.pdf"],
  ["-page.html", "-page.pdf"],
];

// True for URLs with a scheme (`https:`, `mailto:`, ...) or a host (`//...`).
function isAbsolute(href) {
  return /^[a-zA-Z][a-zA-Z0-9+.-]*:/.test(href) || href.startsWith("//");
}

// The URL the document is published at. Falls back to the URL it was loaded
// from.
function documentUrl(meta) {
  const base = meta?.publish?.["base-url"];
  const target = meta?.decker?.target;
  if (!base || !target) return location.href;
  const path = String(target)
    .replaceAll("\\", "/")
    .replace(/^public\//, "");
  return new URL(path, String(base).replace(/\/*$/, "/")).href;
}

// The absolute URL a relative link points to in print, or null for links that
// are left alone.
function printHref(href, docUrl) {
  if (!href || href.startsWith("#") || isAbsolute(href)) return null;
  const url = new URL(href, docUrl);
  for (const [html, pdf] of pdfVersions) {
    if (url.pathname.endsWith(html)) {
      url.pathname = url.pathname.slice(0, -html.length) + pdf;
      // Query and slide anchors mean nothing in a PDF.
      url.search = "";
      url.hash = "";
      break;
    }
  }
  return url.href;
}

function rewriteLinks(meta) {
  const docUrl = documentUrl(meta);
  for (const link of document.querySelectorAll("a[href]")) {
    if (link.hasAttribute("data-html-href")) continue;
    const href = link.getAttribute("href");
    const url = printHref(href, docUrl);
    if (url) {
      link.setAttribute("data-html-href", href);
      link.setAttribute("href", url);
    }
  }
}

function restoreLinks() {
  for (const link of document.querySelectorAll("a[data-html-href]")) {
    link.setAttribute("href", link.getAttribute("data-html-href"));
    link.removeAttribute("data-html-href");
  }
}

function installPdfLinks(meta) {
  const rewrite = () => rewriteLinks(meta);
  window.addEventListener("beforeprint", rewrite);
  if (/print-pdf/i.test(location.search)) {
    // Headless Chrome may print without firing `beforeprint`. Links added
    // later by plugins are caught on load and when the deck is laid out.
    rewrite();
    window.addEventListener("load", rewrite);
    document.addEventListener("decker-pdf-ready", rewrite);
  } else {
    window.addEventListener("afterprint", restoreLinks);
  }
}
