// Jingles: videos played on top of the slides with CTRL + SHIFT + ALT +
// 1 ... 9. The same shortcut again, or ESC, stops a jingle.

// container of the jingle videos
let jingleLayout = null;
const jingles = [];

const DEFAULT_STYLE =
  "display:none; position:absolute; left:0; right:0; top:0; bottom:0; width:100%; height:100%; margin:auto; object-fit:contain; pointer-events:none;";

// Creates the video element of one jingle: vid (path), css (extra styles),
// vol (volume between 0 and 1, default 1)
function createJingle({ vid, css, vol }) {
  const video = document.createElement("video");
  video.style = DEFAULT_STYLE + (css || "");
  if (vol !== undefined && vol !== null && vol !== "") video.volume = Number(vol);
  video.src = vid;
  video.onplay = () => {
    jingleLayout.style.display = "flex";
    video.style.display = "block";
  };
  video.onended = () => hideJingle(video);
  jingleLayout.appendChild(video);
  return video;
}

function isVisible(video) {
  return video.style.display !== "none";
}

// hides the video, and the container when no jingle is visible anymore
function hideJingle(video) {
  video.style.display = "none";
  if (!jingles.some(isVisible)) jingleLayout.style.display = "none";
}

function stopJingle(video) {
  video.pause();
  hideJingle(video);
}

// Plays jingle i from the start, or stops it if it is visible already.
// Other jingles are stopped.
function toggleJingle(i) {
  const video = jingles[i];
  if (isVisible(video)) {
    stopJingle(video);
    return;
  }
  jingles.filter((v) => v !== video).forEach(stopJingle);
  video.currentTime = 0;
  video
    .play()
    .catch((error) =>
      console.error(`Jingles: cannot play ${video.src}:`, error)
    );
}

function setupJingles(config, revealElement) {
  jingleLayout = document.createElement("div");
  jingleLayout.style =
    "display:none; flex-flow: column nowrap; justify-content:center; position:fixed; left:0; right:0; top:0; bottom:0; margin:0; z-index:40; background:none; pointer-events:none;";
  revealElement.appendChild(jingleLayout);
  config.forEach((entry) => jingles.push(createJingle(entry)));
}

// Registered for the capture phase, i.e., before Reveal's key handling, such
// that ESC stops a jingle instead of toggling the overview.
function onKeyDown(evt) {
  if (evt.shiftKey && evt.ctrlKey && evt.altKey) {
    const match = /^Digit([1-9])$/.exec(evt.code);
    const i = match ? Number(match[1]) - 1 : -1;
    if (i >= 0 && i < jingles.length) {
      toggleJingle(i);
      evt.preventDefault();
      evt.stopPropagation();
    }
  } else if (evt.key === "Escape" && jingles.some(isVisible)) {
    jingles.forEach(stopJingle);
    evt.preventDefault();
    evt.stopPropagation();
  }
}

const Plugin = {
  id: "jingles",
  init: (deck) => {
    // jingles are never shown in PDF export: don't load the videos
    if (/print-pdf/i.test(window.location.search)) return;

    const config = deck.getConfig().jingles;
    if (Array.isArray(config) && config.length) {
      setupJingles(config, deck.getRevealElement());
      window.addEventListener("keydown", onKeyDown, true);
    }
  },
};

export default Plugin;
