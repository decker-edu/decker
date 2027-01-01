import { showCompilingBanner, hideCompilingBanner } from "./compiling-banner.js";
import { installPdfLinks } from "./pdf-links.js";

export default initializeDecker;

function initializeDecker(metaUrl) {
  // Provides the Decker meta data and some functions globally. Eventually, this
  // module should be imported by every script that needs access. For now, this is a
  // global variable.

  // We need to fetch this synchronously because code following this function
  // needs access to the global Decker variable.
  const meta = loadMeta(metaUrl);

  // Predicates that all must return true for a requested reload to actually be
  // performed.
  const reloadInhibitors = [];

  window.Decker = {
    // The Decker meta data as passed in from the template.
    meta: meta,

    // Two-letter code of the browser's language, e.g. "de" for "de-DE". Selects
    // the language of interface labels.
    uiLanguage: () => (navigator.language || "en").split("-")[0].toLowerCase(),

    // Find the document anchor object from within an executable Javascript code
    // block module.
    anchor: (meta) => {
      let anchor = document.getElementById(new URL(meta.url).hash.slice(1));
      if (!anchor) console.log("Cannot find anchor for Javascript execution.");
      return anchor;
    },

    // Do something for the Electron app.
    isElectron: () => {
      // Renderer process
      if (
        typeof window !== "undefined" &&
        typeof window.process === "object" &&
        window.process.type === "renderer"
      ) {
        return true;
      }

      // Detect the user agent when the `nodeIntegration` option is set to true
      if (
        typeof navigator === "object" &&
        typeof navigator.userAgent === "string" &&
        navigator.userAgent.indexOf("Electron") >= 0
      ) {
        return true;
      }

      return false;
    },

    // Is the page served by the local development server?
    // (it sends reload requests and stores uploaded files)
    isLocalServer: () => LOCAL_HOSTS.includes(location.hostname),

    // Adds a reload inhibitor.
    addReloadInhibitor: (predicate) => {
      reloadInhibitors.push(predicate);
    },

    // Removes a reload inhibitor.
    removeReloadInhibitor: (predicate) => {
      const index = reloadInhibitors.indexOf(predicate);
      if (index !== -1) reloadInhibitors.splice(index, 1);
    },

    tripleClick: (callback) => {
      let pushCount = 0;
      let lastPush = null;

      return () => {
        let now = Date.now();
        if (lastPush && now - lastPush < 500) {
          pushCount++;
        } else {
          pushCount = 1;
        }
        lastPush = now;

        if (pushCount == 3) {
          pushCount = 0;
          callback();
        }
      };
    },

    addURLSearchParameter: (mode) => {
      const url = new URL(window.location);
      url.searchParams.set(mode, "1");
      history.replaceState(null, null, url);
    },
    removeURLSearchParameter: (mode) => {
      const url = new URL(window.location);
      url.searchParams.delete(mode);
      history.replaceState(null, null, url);
    },
  };

  // Links to other decks and pages point to their PDFs in print.
  installPdfLinks(meta);

  // Finally, opens a web socket connection and listens to reload requests from the server.
  // If all of the registered inhibitors return true, the reload is performed.
  window.addEventListener("load", () => {
    if (window.Decker.isLocalServer()) {
      const source = new EventSource("/reload");
      // Meta data booleans may arrive as strings.
      const banner = String(meta["compiling-banner"]) !== "false";
      source.onmessage = function (event) {
        if (event.data.startsWith("compiling!")) {
          if (banner) showCompilingBanner();
        } else if (event.data.startsWith("reload!")) {
          hideCompilingBanner();
          console.log("Reload requested.");
          if (reloadInhibitors.every((p) => p())) {
            console.log("Reload authorized.");
            window.location.reload();
          } else {
            console.log("Reload inhibited.");
          }
        }
      };
    }
  });
}

// Host names of the local development server, which sends reload requests
const LOCAL_HOSTS = ["localhost", "0.0.0.0", "127.0.0.1", "[::1]"];

// Loads the meta data synchronously. On failure, logs an error and returns
// empty meta data, such that the global Decker object still exists.
function loadMeta(metaUrl) {
  try {
    const req = new XMLHttpRequest();
    req.open("GET", metaUrl, false /* fetch synchronously */);
    req.send();
    if (req.status !== 200 && req.status !== 0)
      throw new Error(`HTTP status ${req.status}`);
    return JSON.parse(req.responseText);
  } catch (error) {
    console.error(`Decker: cannot load meta data from ${metaUrl}:`, error);
    return {};
  }
}
