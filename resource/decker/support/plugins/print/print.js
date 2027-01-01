import * as colorScheme from "../../js/color-scheme.js";

// reference to Reveal object
let Reveal;

// headless Chrome, e.g. the PDF exporter of `decker pdf`
const headless =
  /HeadlessChrome/.test(navigator.userAgent) || navigator.webdriver;

/* Called on "ready", in all modes: for non-centered decks, set the height of
 * all slides to Reveal's slide height.
 */
function setHeight() {
  if (!Reveal.getConfig().center) {
    const height = Reveal.getConfig().height;
    Reveal.getSlides().forEach(function (slide) {
      slide.style.height = height + "px";
    });
  }
}

// pandoc puts footers into a <p> element, which
// makes positioning w.r.t. slide bottom difficult.
// hence we remove these p-elements and put the
// footers as children of the slide element
// Changes by Hauer: Moved footer not into the slide
// element, but the decker wrapper element
function fixFooters() {
  const slides = Reveal.getSlides();
  for (const slide of slides) {
    const deckerWrapper = slide.querySelector(".decker");
    if (!deckerWrapper) {
      console.error("No decker wrapper found.", slide);
      continue;
    }
    // static list: moving footers must not reorder it while iterating
    for (const footer of slide.querySelectorAll(".footer")) {
      const parent = footer.parentElement;
      if (parent.nodeName === "P") {
        deckerWrapper.appendChild(footer);
        if (parent.childNodes.length === 0) {
          parent.remove();
        }
      }
    }
  }
}

/* check whether the current slide is too tall and print error in that case */
function checkHeight() {
  const configHeight = Reveal.getConfig().height;
  const slide = Reveal.getCurrentSlide();
  const decker = slide.querySelector(".decker");
  if (decker) {
    const scrollHeight = decker.scrollHeight;
    if (scrollHeight > configHeight) {
      console.warn(
        "slide " +
          slideNumber() +
          " is " +
          (scrollHeight - configHeight) +
          "px too high"
      );
      slide.style.border = "1px dashed red";
    } else {
      slide.style.border = "";
    }
  } else {
    console.error("[PRINT] slide has no decker container");
    console.error(slide);
  }
}

/* return string with current slide number */
function slideNumber() {
  const idx = Reveal.getIndices();
  return idx.v > 0
    ? "(h:" + (idx.h + 1) + ", v:" + (idx.v + 1) + ")"
    : idx.h + 1;
}

/* load iframes that are marked with class 'pdf'.
 * used to include simple Javascript demos in PDF
 */
function setupIframes() {
  for (let e of document.querySelectorAll(
    ".reveal section .media .print iframe[data-src]"
  )) {
    e.src = e.getAttribute("data-src");
  }
}

/*
 * Remove controls from videos, since they mess up printing.
 * Show video frame at t=1s to avoid black frames at t=0s.
 */
async function setupVideos() {
  // background videos
  for (const slide of document.querySelectorAll(
    ".reveal section[data-background-video]"
  )) {
    const src = slide.getAttribute("data-background-video");
    if (!src.includes("#t="))
      slide.setAttribute("data-background-video", src + "#t=1.0");
  }

  // videos on slides: load the frame at 1s, unless they have a poster
  const posterFrames = [];
  for (const video of document.querySelectorAll(".reveal section video")) {
    if (video.hasAttribute("data-src") && !video.hasAttribute("poster"))
      posterFrames.push(showPosterFrame(video));
    video.removeAttribute("data-src");
    video.removeAttribute("controls");
    video.removeAttribute("data-autoplay");
    video.removeAttribute("autoplay");
  }
  await Promise.all(posterFrames);
}

// Loads the video at t=1s. Resolves when the frame can be shown, on error, or
// after 2s at the latest.
function showPosterFrame(video) {
  return new Promise((resolve) => {
    let src = video.getAttribute("data-src");
    if (!src.includes("#t=")) src += "#t=1.0";
    video.addEventListener("canplay", resolve, { once: true });
    video.addEventListener("error", resolve, { once: true });
    video.src = src;
    setTimeout(resolve, 2000);
  });
}

// set title, such that the exported PDF has the same filename
function setupTitle() {
  const filename = window.location.pathname.split("/").pop();
  document.title = filename.replace(/\.html$/, "") + ".pdf";
}

function injectStyleSheet(css) {
  const style = document.createElement("style");
  style.textContent = css;
  document.head.append(style);
}

// Reveal messes up the page margin when printing multi-page slides.
// In particular this happens for extra whiteboard pages.
// This function set's Reveal's margin to zero and instead
// implements the page margin through CSS.
function setupMargin() {
  const width = Reveal.getConfig().width;
  const height = Reveal.getConfig().height;
  const margin = Reveal.getConfig().margin;
  const marginX = Math.floor(0.5 * width * margin);
  const marginY = Math.floor(0.5 * height * margin);
  // override Reveals page size and setting (hence !important)
  let css = `@page{size: ${width}px ${height}px !important; margin: ${marginY}px ${marginX}px !important;} `;
  // add transparent top border to prevent margin of page and margin of first element
  // on a slide (mostly h1) to collapse. Not on vertical stacks: they stay in
  // the flow, empty, in front of the pages, and would push the pages down.
  css += `.reveal .slides section:not(.stack) { border-top: 1px solid transparent; }`;
  injectStyleSheet(css);
  Reveal.configure({ margin: 0.0 });
}

// Reveal's print view skips vertical stacks only if they have class "stack",
// which Reveal adds in slide(). That runs after the print layout if the
// document has already loaded when Reveal starts. Unmarked stacks get a page
// of their own: an empty one, plus copies of the whole stack for each fragment
// step, with the sub-slides drawn on top of each other.
function markStacks() {
  for (const section of document.querySelectorAll(".reveal .slides > section")) {
    if (section.querySelector("section")) section.classList.add("stack");
  }
}

// Largest scale factor s <= 1 such that the interval [lo, hi], scaled by s
// around origin o, fits into [0, size].
function fitScale(lo, hi, o, size) {
  let s = 1;
  if (hi > size && hi > o) s = Math.min(s, (size - o) / (hi - o));
  if (lo < 0 && lo < o) s = Math.min(s, o / (o - lo));
  return Math.max(s, 0);
}

// True if the whiteboard plugin has put annotations on this slide.
function hasAnnotations(slide) {
  const svg = slide.querySelector(":scope > svg.whiteboard");
  return !!svg && svg.childElementCount > 0;
}

// Overfull slides would either be clipped or spill onto additional PDF pages.
// Instead, scale the slide content (div.alignment) down until it fits on one
// page. Must run after Reveal's print layout ("pdf-ready") and after all
// "ready" handlers (e.g. the whiteboard sets slide heights). Slides with
// whiteboard annotations are left alone, since the annotations are positioned
// relative to the unscaled content and may extend the slide over multiple
// pages.
function fitOverfullSlides() {
  const config = Reveal.getConfig();
  if (config.pdfFitOverflow === false) return;

  const size = Reveal.getComputedSlideSize(
    window.innerWidth,
    window.innerHeight
  );
  const pageHeight =
    Math.floor(size.height * (1 + config.margin)) + config.pdfPageHeightOffset;

  for (const page of document.querySelectorAll(".reveal .slides .pdf-page")) {
    const slide = page.querySelector(":scope > section");
    const content = slide?.querySelector(":scope > .decker > .alignment");
    if (!content || hasAnnotations(slide)) continue;

    const W = slide.clientWidth;
    const H = slide.clientHeight;
    const sr = slide.getBoundingClientRect();
    const cr = content.getBoundingClientRect();

    // Content extent relative to the slide, including overflowing descendants.
    const x0 = cr.left - sr.left;
    const y0 = cr.top - sr.top;
    const x1 = x0 + Math.max(cr.width, content.scrollWidth);
    const y1 = y0 + Math.max(cr.height, content.scrollHeight);

    // Centered slides shrink towards their center, others towards the top.
    const centered = slide.classList.contains("center");
    const ox = x0 + cr.width / 2;
    const oy = centered ? y0 + cr.height / 2 : y0;

    const s = Math.min(fitScale(x0, x1, ox, W), fitScale(y0, y1, oy, H));
    const scale = s < 0.999;

    if (scale) {
      content.style.transformOrigin = `${ox - x0}px ${oy - y0}px`;
      content.style.transform = `scale(${s})`;
      // Without clipping the wrapper, Chrome's PDF output lost parts of the
      // scaled content (text below some point, whole chart canvases),
      // although it fits on the page.
      content.parentElement.style.overflow = "clip";

      console.log(
        `[PRINT] scaled overfull slide '${slide.id}' by ${s.toFixed(3)}`
      );
    }

    // Reveal allocates ceil(section.scrollHeight / page height) pages per
    // slide. Besides overflowing content, a slide whose section ends only
    // slightly below the page (while its content fits) also gets a second,
    // blank page with just the slide number. Keep the slide on one page.
    if (scale || page.offsetHeight > pageHeight) {
      page.style.height = pageHeight + "px";
      slide.style.top = Math.max((pageHeight - size.height) / 2, 0) + "px";
      if (!scale)
        console.log(`[PRINT] slide '${slide.id}' fits: reduced to one page`);
    }
  }
}

// Tells the PDF exporter (Text.Decker.Internal.PdfExport) that the deck is
// completely laid out. The flag covers exporters that start listening late.
function signalPdfReady() {
  window.deckerPdfReady = true;
  document.dispatchEvent(new Event("decker-pdf-ready"));
}

// export the plugin
const Plugin = {
  id: "print",

  init: async function (deck) {
    Reveal = deck;

    Reveal.on("ready", fixFooters);
    Reveal.on("ready", setHeight);
    if (Reveal.getConfig().checkOverflow) {
      Reveal.on("slidechanged", checkHeight);
    }

    /* are we exporting a PDF? */
    if (/print-pdf/i.test(window.location.search)) {
      // Reveal fires "pdf-ready" and "ready" in either order. The final layout
      // is known only after both.
      const revealReady = new Promise((r) => Reveal.on("ready", r));
      const printReady = new Promise((r) => Reveal.on("pdf-ready", r));
      Promise.all([revealReady, printReady, document.fonts.ready])
        .then(() => new Promise((r) => setTimeout(r, 0)))
        .then(fitOverfullSlides)
        .catch((err) => console.error("[PRINT] fitting slides failed:", err))
        .finally(signalPdfReady);

      markStacks();
      setupIframes();
      await setupVideos();
      setupTitle();
      setupMargin();
      colorScheme.updateHTML();

      // automatically open the print dialog, but not in headless Chrome (e.g.
      // `decker pdf`, where it would collide with the exporter's printing)
      if (!headless && !Decker.isElectron()) {
        document.addEventListener("decker-pdf-ready", function () {
          setTimeout(window.print, 2000);
        });
      }
    }
  },
};

export default Plugin;
