// reference to Reveal object
let Reveal;

/* this function is called inbetween just before Reveal's setupPDF.
 * We setup the minimum height of slide elements to Reveal's page height.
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
    const footers = slide.getElementsByClassName("footer");
    for (const footer of footers) {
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
  const headless =
    /HeadlessChrome/.test(window.navigator.userAgent) || navigator.webdriver;
  let numVideos = 0;
  // TODO: IS THIS NEEDED ANYMORE?
  const maxVideos = 99; // headless Chrome might stall for too many videos

  // go through all slides
  for (let slide of document.getElementsByTagName("section")) {
    // do we have a background video?
    if (slide.hasAttribute("data-background-video")) {
      // avoid headless Chrome bug
      if (headless && numVideos >= maxVideos) {
        slide.removeAttribute("data-background-video");
      } else {
        // play video to 0.5s to get a poster frame
        let src = slide.getAttribute("data-background-video");
        if (!src.includes("#t=")) {
          src = src + "#t=1.0";
          slide.setAttribute("data-background-video", src);
        }
      }
      numVideos++;
    }

    // do we have videos on this slide?
    for (let video of slide.getElementsByTagName("video")) {
      // play video to 0.5s to get a poster frame,
      // but only if we don't have a poster already
      if (video.hasAttribute("data-src") && !video.hasAttribute("poster")) {
        // avoid headless Chrome bug
        if (headless && numVideos >= maxVideos) {
          video.src = "";
          // video.style.border = "3px solid red";
        } else {
          await showPosterFrame(video);
          // video.style.border = "3px solid lightgreen";
        }
      }
      video.removeAttribute("data-src");
      video.removeAttribute("controls");
      video.removeAttribute("data-autoplay");
      video.removeAttribute("autoplay");
      numVideos++;
    }
  }
}

function showPosterFrame(video) {
  return new Promise((resolve, reject) => {
    try {
      let src = video.getAttribute("data-src");
      if (!src.includes("#t=")) src = src + "#t=1.0";

      // Check if the video is not already ready, than we can skip the rest.
      if (video.readyState >= video.HAVE_FUTURE_DATA) {
        resolve();
        return;
      }

      // Wait for the video to render the thumbnail at 1.0 seconds by checking if it's ready to play
      video.oncanplay = () => {
        resolve();
      };
      video.src = src;

      // If the video takes longer than two seconds to load, their might be an error in the video so we should skip it!
      setTimeout(resolve, 2000);
    } catch (err) {
      reject(err);
    }
  });
}

// set title, such that the exported PDF has the same filename
function setupTitle() {
  const url = window.location.pathname;
  const filename = url.substring(url.lastIndexOf("/") + 1);
  const basename = filename.substring(0, url.lastIndexOf("."));
  document.title = basename + "pdf";
}

// copied from reveal.js
function injectStyleSheet(value) {
  var tag = document.createElement("style");
  tag.type = "text/css";
  if (tag.styleSheet) {
    tag.styleSheet.cssText = value;
  } else {
    tag.appendChild(document.createTextNode(value));
  }
  document.getElementsByTagName("head")[0].appendChild(tag);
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
    if (s >= 0.999) continue;

    content.style.transformOrigin = `${ox - x0}px ${oy - y0}px`;
    content.style.transform = `scale(${s})`;

    // Reveal may have allocated multiple pages for the overflowing content.
    page.style.height = pageHeight + "px";
    slide.style.top = Math.max((pageHeight - size.height) / 2, 0) + "px";

    console.log(
      `[PRINT] scaled overfull slide '${slide.id}' by ${s.toFixed(3)}`
    );
  }
}

// Tells the PDF exporter (Text.Decker.Internal.PdfExport) that the deck is
// completely laid out. The flag covers exporters that start listening late.
function signalPdfReady() {
  window.deckerPdfReady = true;
  document.dispatchEvent(new Event("decker-pdf-ready"));
}

// Corrects the color mode for pdf export by applying the correct classes to the document.
function correctColorMode() {
  if (sessionStorage.getItem("color-mode") == "dark") {
    document.documentElement.classList.remove("light");
    document.documentElement.classList.add("dark");
    sessionStorage.setItem("color-mode", "dark");
  } else {
    document.documentElement.classList.remove("dark");
    document.documentElement.classList.add("light");
    sessionStorage.setItem("color-mode", "light");
  }
}

// export the plugin
const Plugin = {
  id: "print",

  init: async function (deck) {
    Reveal = deck;

    Reveal.addEventListener("ready", fixFooters);
    Reveal.addEventListener("ready", setHeight);
    if (Reveal.getConfig().checkOverflow) {
      Reveal.addEventListener("slidechanged", checkHeight);
    }

    /* are we exporting a PDF? */
    var pdf = !!window.location.search.match(/print-pdf/gi);
    if (pdf) {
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
      correctColorMode();

      // automatically press the print button when not in headless mode
      if (!navigator.webdriver && !Decker.isElectron()) {
        document.addEventListener("decker-pdf-ready", function () {
          setTimeout(window.print, 2000);
        });
      }
    }
  },
};

export default Plugin;
