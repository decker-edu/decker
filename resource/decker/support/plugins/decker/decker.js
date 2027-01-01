let Reveal;

// store href *before* reveal modifies it (adds hash of title slide)
const deckPathname = location.pathname;

// is the user generating a PDF?
const printMode = /print-pdf/i.test(window.location.search);
const presenterStartup = /presenter/i.test(window.location.search);

// view menu button
let pluginButton = undefined;

// number of slides for computing percentage of progress
let totalSlides;

const LABELS = {
  en: {
    activate_presenter_mode: "Activate Presenter Mode (P,P,P)",
    deactivate_presenter_mode: "Deactivate Presenter Mode (P,P,P)",
    presenter_mode_on: `<span>Presenter Mode: <strong style="color:var(--accent3);">ON</strong></span>`,
    presenter_mode_off: `<span>Presenter Mode: <strong style="color:var(--accent1);">OFF</strong></span>`,
    presenter_mode_key: "Toggle Presenter Mode (Triple Click)",
    fullscreen_enter: "Display embedding in fullscreen",
    fullscreen_leave: "Leave fullscreen",
    continue_question: (slide) => `Continue on slide ${slide}?`,
    continue_yes: "Yes",
    continue_no: "No"
  },
  de: {
    activate_presenter_mode: "Präsentationsmodus anschalten (P,P,P)",
    deactivate_presenter_mode: "Präsentationsmodus abschalten (P,P,P)",
    presenter_mode_on: `<span>Präsentationsmodus: <strong style="color:var(--accent3);">AN</strong></span>`,
    presenter_mode_off: `<span>Präsentationsmodus: <strong style="color:var(--accent1);">AUS</strong></span>`,
    presenter_mode_key: "Präsentationsmodus umschalten (dreifach drücken)",
    fullscreen_enter: "Einbettung in Vollbild anzeigen",
    fullscreen_leave: "Vollbild verlassen",
    continue_question: (slide) => `Bei Folie ${slide} weitermachen?`,
    continue_yes: "Ja",
    continue_no: "Nein"
  }
};

// labels in the interface language, set in init()
let l10n = LABELS.en;

// localStorage throws if storage is blocked (e.g. in a sandboxed iframe or
// with third-party storage disabled); progress is then simply not kept
function storageGet(key) {
  try {
    return localStorage.getItem(key);
  } catch {
    return null;
  }
}
function storageSet(key, value) {
  try {
    localStorage.setItem(key, value);
  } catch {}
}

// Fix some decker-specific things when slides are loaded
function onStart() {
  fixAutoplayWithStart();
  fixLinks();
  currentDate();
  prepareTaskLists();
  prepareCodeHighlighting();

  Reveal.addEventListener("ready", () => {
    prepareFullscreenIframes();
    prepareFlashPanel();
    preparePresenterMode();
    prepareImageCompare();

    if (!printMode) {
      /* update deck progress on slide change (and now!)*/
      totalSlides = Reveal.getTotalSlides(); // has to be done here!
      Reveal.addEventListener("slidechanged", (event) =>
        slideChanged(event.currentSlide)
      );
      updateProgress();

      continueWhereYouLeftOff();

      // add presenter mode button to menu
      if (Reveal.hasPlugin("decker-menu")) {
        const menuPlugin = Reveal.getPlugin("decker-menu");
        if (!!menuPlugin.addPluginButton) {
          pluginButton = menuPlugin.addPluginButton(
            "decker-menu-presenter-button",
            "fas fa-chalkboard-teacher",
            l10n.activate_presenter_mode,
            togglePresenterMode
          );
          pluginButton.setAttribute("aria-pressed", "false");
        }
      }

      // more presenter mode...
      Decker.addPresenterModeListener(onPresenterMode);
      if (presenterStartup) {
        togglePresenterMode();
      }

      /* stop video before exiting presentation, which 
        triggers slide change, which triggers progress update */
      if (Reveal.hasPlugin("explain")) {
        window.addEventListener("beforeunload", () => {
          const explainPlugin = Reveal.getPlugin("explain");
          if (explainPlugin.isVideoPlaying()) {
            explainPlugin.stopVideo();
          }
        });
      }
    }
  });
}

// Use Wake Lock API to prevent display from going to sleep, which would cause video recording to break.
// The browser releases the lock when the page is hidden; it is requested
// again once the page is visible (requests from hidden pages fail).
let wakeLock = null;
let wakeLockWanted = false;
async function requestWakeLock() {
  wakeLockWanted = true;
  if (!("wakeLock" in navigator)) return;
  if (wakeLock || document.visibilityState !== "visible") return;
  try {
    const lock = await navigator.wakeLock.request("screen");
    // presenter mode may have been switched off while waiting
    if (!wakeLockWanted || wakeLock) {
      lock.release();
      return;
    }
    wakeLock = lock;
    wakeLock.addEventListener("release", wakeLockReleased);
    console.log("Enabled WakeLock, display will not go to sleep");
  } catch (err) {
    console.error("Failed to request WakeLock, display may go to sleep", err);
  }
}
async function releaseWakeLock() {
  wakeLockWanted = false;
  if (wakeLock) {
    const lock = wakeLock;
    wakeLock = null;
    await lock.release();
    console.log("Disabled WakeLock, display may go to sleep again");
  }
}
function wakeLockReleased(event) {
  // ignore locks released by releaseWakeLock()
  if (event.target !== wakeLock) return;
  wakeLock = null;
  if (wakeLockWanted && document.visibilityState === "visible") {
    console.log("WakeLock was released, re-request it");
    requestWakeLock();
  }
}
document.addEventListener("visibilitychange", () => {
  if (wakeLockWanted && document.visibilityState === "visible") {
    requestWakeLock();
  }
});

async function onPresenterMode(isActive) {
  if (isActive) {
    // request wake lock: display cannot go to sleep
    requestWakeLock();
  } else {
    // release wake lock, display may go to sleep again
    releaseWakeLock();
  }
}

// Reveal's autoplay rewinds media to 0 before playing, which discards the
// start time of a media fragment (#t=start,stop). Seek forward to the start
// if playback would begin before it; resuming after a pause is left alone.
function fixAutoplayWithStart() {
  for (let vid of document.getElementsByTagName("video")) {
    vid.addEventListener("play", (e) => {
      const start = mediaFragmentStart(e.target.currentSrc);
      if (start > 0 && e.target.currentTime < start) {
        e.target.currentTime = start;
      }
    });
  }
}

// Start time in seconds of a temporal media fragment, e.g. #t=10,20,
// #t=1.5, #t=npt:1:30 or #t=0:01:30. Returns 0 if there is none.
function mediaFragmentStart(src) {
  const match = src.match(/#(?:.*&)?t=(?:npt:)?([\d:.]+)/);
  if (!match) return 0;
  const seconds = match[1]
    .split(":")
    .reduce((total, part) => total * 60 + parseFloat(part), 0);
  return Number.isFinite(seconds) ? seconds : 0;
}

function fixLinks() {
  for (let a of document.querySelectorAll("a")) {
    if (!a.href) continue;
    // skip links in SVGs (e.g. MathJax)
    if (a.href.baseVal) continue;

    const url = new URL(a.href);

    // fix bibtex links
    if (url.hash && url.hash.startsWith("#ref-")) {
      // find linked element
      let e = document.getElementById(url.hash.substring(1));
      if (e) {
        // find enclosing slide/section
        let s = e.closest("section");
        if (s && s.id) {
          // change hash to ID of section
          url.hash = "#" + s.id;
          a.href = url.href;
        }
      }
      continue;
    }

    // links within the document (e.g. to a slide) stay in this window
    if (a.getAttribute("href").startsWith("#")) continue;

    // open all other links in new window/tab
    if (!a.target) {
      a.target = "_blank";
    }
  }
}

// Replace date string on title slide with current date
// if string provided for date in yaml header is "today"
function currentDate() {
  const date = document.querySelector(".date");
  if (!date || date.textContent.trim() !== "today") return;

  // local date as YYYY-MM-DD (toISOString would give the UTC date)
  const now = new Date();
  const pad = (n) => String(n).padStart(2, "0");
  date.textContent = `${now.getFullYear()}-${pad(now.getMonth() + 1)}-${pad(now.getDate())}`;
}

function prepareTaskLists() {
  for (let cb of document.querySelectorAll(
    '.reveal ul>li>label>input[type="checkbox"]'
  )) {
    const li = cb.parentElement.parentElement;
    li.classList.add(cb.checked ? "task-yes" : "task-no");
    const ul = li.parentElement;
    ul.classList.add("task-list");
  }
}

// wrap iframe demos in a div that offers a fullscreen button.
// the button is only added if the browser supports the Fullscreen API;
// the div is added in any case to make the css simpler.
function prepareFullscreenIframes() {
  for (let iframe of document.querySelectorAll(
    ":not(.fs-container)>figure.iframe>iframe"
  )) {
    // wrap div around iframe
    var parent = iframe.parentElement;
    var div = document.createElement("div");
    div.classList.add("fs-container");
    div.style.width = iframe.style.width || "100%";
    div.style.height = iframe.style.height || "100%";
    if (iframe.classList.contains("stretch")) {
      div.classList.add("stretch");
      iframe.classList.remove("stretch");
    }
    parent.insertBefore(div, iframe);
    div.appendChild(iframe);

    // iframe should be full width/height within div
    iframe.style.width = "100%";
    iframe.style.height = "100%";

    // if fullscreen API is not supported then don't add the button
    if (!div.requestFullscreen) continue;

    // add fullscreen button
    var btn = document.createElement("button");
    btn.classList.add("fs-button");
    setFullscreenButton(btn, false);
    div.btn = btn;
    div.prepend(btn);

    // handle button click: enter/exit fullscreen
    btn.onclick = function () {
      var doc = window.document;
      var container = this.parentElement;
      if (doc.fullscreenElement == container) {
        doc.exitFullscreen();
      } else {
        container.requestFullscreen();
      }
    };

    // handle fullscreen change: adjust button icon and label
    div.onfullscreenchange = function () {
      setFullscreenButton(this.btn, document.fullscreenElement === this);
    };
  }
}

// icon and label of an iframe's fullscreen button
function setFullscreenButton(btn, isFullscreen) {
  const icon = isFullscreen
    ? "fa-down-left-and-up-right-to-center"
    : "fa-up-right-and-down-left-from-center";
  const label = isFullscreen ? l10n.fullscreen_leave : l10n.fullscreen_enter;
  btn.innerHTML = `<i class="fas ${icon}"></i>`;
  btn.title = label;
  btn.ariaLabel = label;
}

// Called on slide changes, by Reveal and by the handout plugin (which
// scrolls instead of changing slides and fires no slidechanged events)
function slideChanged(slide) {
  updateProgress(slide);
  // leaving the title slide dismisses "continue on slide ...?"
  const index = Reveal.getIndices(slide ?? Reveal.getCurrentSlide());
  if (continueDialog && index && (index.h != 0 || index.v != 0)) {
    continueDialog.close();
  }
}

function updateProgress(slide) {
  // store current slide index in localStorage
  if (!slide) slide = Reveal.getCurrentSlide();
  const slideIndex = Reveal.getIndices(slide);
  if (slideIndex) {
    // store current slide index (when not on first page)
    if (slideIndex.h > 0)
      storageSet(deckPathname, JSON.stringify(slideIndex));

    // compute percentage of slides visited
    const idx = slideIndex.h + 1; // starts at 0
    const percent = Math.round((100.0 * idx) / totalSlides);
    const key = deckPathname + "-percentage";

    // store percentage
    const percentBefore = Number(storageGet(key)) || 0;
    if (percent > percentBefore) {
      storageSet(key, percent);
    }
  }
}

// the "continue on slide ...?" dialog while it is shown
let continueDialog = null;

function continueWhereYouLeftOff() {
  // if *-deck.html was opened on the title slide,
  // and if user has visited this slide decks before,
  // then ask user whether to jump to slide where he/she left off

  // only on the title slide
  const slideIndex = Reveal.getIndices();
  if (!slideIndex || slideIndex.h != 0 || slideIndex.v != 0) return;

  // ...and if a slide other than the title slide was stored
  let storedIndex = null;
  try {
    storedIndex = JSON.parse(storageGet(deckPathname));
  } catch (e) {
    console.warn("Ignoring invalid stored slide index", e);
  }
  if (!storedIndex || !Number.isInteger(storedIndex.h) || storedIndex.h == 0)
    return;

  const slideNumber = storedIndex.h + 1;

  const dialog = document.createElement("dialog");
  dialog.id = "continue-dialog";
  dialog.setAttribute("aria-labelledby", "continue-label");
  dialog.innerHTML = `
    <span id="continue-label"></span>
    <button type="button" id="continue-yes" autofocus></button>
    <button type="button" id="continue-no"></button>`;
  dialog.querySelector("#continue-label").textContent =
    l10n.continue_question(slideNumber);
  const yes = dialog.querySelector("#continue-yes");
  const no = dialog.querySelector("#continue-no");
  yes.textContent = l10n.continue_yes;
  no.textContent = l10n.continue_no;

  const close = () => dialog.close();
  yes.addEventListener("click", () => {
    close();
    Reveal.slide(storedIndex.h, storedIndex.v);
  });
  no.addEventListener("click", close);

  // Space, Enter and Esc belong to the dialog; keep them from Reveal (which
  // would go to the next slide or open the overview). Other keys, e.g. arrows,
  // still navigate the slides, which closes the dialog.
  dialog.addEventListener("keydown", (event) => {
    if (![" ", "Enter", "Escape"].includes(event.key)) return;
    event.stopPropagation();
    if (event.key === "Escape") close();
  });

  // slideChanged() closes it when the user leaves the title slide
  continueDialog = dialog;
  dialog.addEventListener("close", () => {
    continueDialog = null;
    dialog.remove();
  });

  document.body.appendChild(dialog);
  // not modal: the deck stays usable, changing the slide dismisses it
  dialog.show();
}

function prepareFlashPanel() {
  let pending = [];
  let interval = null;

  // This is why this needs to run after Reveal is ready.
  let revealElement = Reveal.getRevealElement();
  let viewport = revealElement.parentElement;
  if (viewport) {
    const panelHtml = `<div id="decker-flash-panel" popover>
      <div class="content" role="alert" aria-live="assertive"></div>
    </div>`;
    viewport.insertAdjacentHTML("beforeend", panelHtml);

    let panel = viewport.querySelector("#decker-flash-panel");
    let content = viewport.querySelector("#decker-flash-panel div.content");

    let update = (msg) => {
      if (msg) {
        // One more message.
        if (interval) {
          pending.push(msg);
        } else {
          interval = setInterval(update, 1000);
          content.innerHTML = msg;
          panel.showPopover();
        }
      } else {
        // Called by interval timer. No new message.
        if (pending.length != 0) {
          content.innerHTML = pending.shift();
        } else {
          clearInterval(interval);
          interval = null;
          panel.hidePopover();
        }
      }
    };

    Decker.flashMessage = update;
  } else {
    console.error(
      "Element is missing: getRevealElement (This is seriously wrong)"
    );
    Decker.flashMessage = console.log;
  }
}

let presenterMode = false;
let listeners = [];
let viewportElement = undefined;

function togglePresenterMode(state) {
  presenterMode = typeof state === "boolean" ? state : !presenterMode;

  if (presenterMode) {
    /* make sure handout mode is turned off */
    if (Reveal.hasPlugin("handout")) {
      const handoutPlugin = Reveal.getPlugin("handout");
      if (handoutPlugin.isActive()) {
        handoutPlugin.toggle();
      }
    }

    viewportElement.classList.add("presenter-mode");
  } else {
    viewportElement.classList.remove("presenter-mode");
  }

  // the menu button is missing in print mode or without the menu plugin
  if (pluginButton) {
    pluginButton.ariaPressed = presenterMode ? "true" : "false";
    pluginButton.setLabel(
      presenterMode
        ? l10n.deactivate_presenter_mode
        : l10n.activate_presenter_mode
    );
  }

  for (let callback of listeners) {
    callback(presenterMode);
  }
}

// Setup the presenter mode toggle key binding and notification machinery.
function preparePresenterMode() {
  if (!Decker)
    throw "Global Decker object is missing. This is seriously wrong.";

  // This is why this needs to run after Reveal is ready.
  viewportElement = Reveal.getViewportElement();
  let revealElement = Reveal.getRevealElement();
  if (!revealElement)
    throw "Reveal slide element is missing. This is seriously wrong.";

  Decker.addPresenterModeListener = (callback) => {
    listeners.push(callback);
  };

  Decker.removePresenterModeListener = (callback) => {
    listeners = listeners.filter((cb) => cb !== callback);
  };

  Decker.isPresenterMode = () => {
    return presenterMode;
  };

  Decker.togglePresenterMode = (b) => {
    togglePresenterMode(b);
  };

  /* prevent reload when in presenter mode */
  Decker.addReloadInhibitor(() => !Decker.isPresenterMode());

  Reveal.addKeyBinding(
    {
      keyCode: 80,
      key: "P",
      description: l10n.presenter_mode_key
    },

    Decker.tripleClick(() => {
      togglePresenterMode();
      Decker.flashMessage(
        Decker.isPresenterMode()
          ? l10n.presenter_mode_on
          : l10n.presenter_mode_off
      );
    })
  );
}

const Plugin = {
  id: "decker",
  init: (reveal) => {
    Reveal = reveal;
    Decker.Reveal = reveal;
    l10n = LABELS[Decker.uiLanguage()] ?? LABELS.en;
    onStart();
  },
  slideChanged: slideChanged
};

function prepareImageCompare() {
  function adjustWidth(evt) {
    // get container and its width
    const container = this;
    const containerWidth = container.offsetWidth;

    // pointer position relative to the container (offsetX would be relative
    // to the element under the pointer, e.g. a caption); the container may
    // be scaled by Reveal, so convert from screen to layout pixels
    const rect = container.getBoundingClientRect();
    const scale = rect.width / containerWidth || 1;
    const mouseX = (evt.clientX - rect.left) / scale;
    const newWidth = (mouseX * 100) / containerWidth;

    // adjust width of left image
    const leftImage = container.querySelector(".media:first-child");
    if (leftImage && mouseX > 15 && mouseX < containerWidth - 20) {
      leftImage.style.width = newWidth + "%";
    }

    // prevent triggering slide change through finger swipe
    evt.preventDefault();
    evt.stopPropagation();
    return false;
  }

  document.querySelectorAll(".image-compare").forEach((container) => {
    container.addEventListener("pointerdown", adjustWidth, true);
    container.addEventListener("pointermove", adjustWidth, true);
  });
}

function prepareCodeHighlighting() {
  for (let code of document.querySelectorAll("pre>code")) {
    var pre = code.parentElement;

    // if line numbers to be highlighted are specified...
    if (pre.hasAttribute("data-line-numbers")) {
      // ...copy them from <pre> to <code>
      code.setAttribute(
        "data-line-numbers",
        pre.getAttribute("data-line-numbers")
      );
    }
    // otherwise, if we specified .line-numbers...
    else if (pre.classList.contains("line-numbers")) {
      // ...set empty attribute data-line-numbers,
      // so reveal adds line numbers w/o highlighting
      code.setAttribute("data-line-numbers", "");
    }

    // construct caption
    if (pre.hasAttribute("data-caption")) {
      var parent = pre.parentElement;
      var figure = document.createElement("figure");
      var caption = document.createElement("figcaption");
      var content = pre.getAttribute("data-caption");

      parent.insertBefore(figure, pre);
      figure.appendChild(pre);
      figure.appendChild(caption);
      caption.innerHTML = content.trim();
    }
  }
}

export default Plugin;
