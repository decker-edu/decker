import { showCompilingBanner, hideCompilingBanner } from "./compiling-banner.js";
import { installPdfLinks } from "./pdf-links.js";

export default initializeDecker;

function initializeDecker(metaUrl) {
  // Provides the Decker meta data and some functions globally. Eventually, this
  // module should be imported by every script that needs access. For now, this is a
  // global variable.

  // We need to fetch this asynchronously because code following this function needs
  // access to the global Decker variable.
  let req = new XMLHttpRequest();
  req.open("GET", metaUrl, false /* fetch synchronously */);
  req.send();
  let meta = JSON.parse(req.responseText);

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

      // Main process
      if (
        typeof process !== "undefined" &&
        typeof process.versions === "object" &&
        !!process.versions.electron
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

    // List of predicates that all must return true for a requested reload to
    // actually be performed.
    // Adds a reload inhibitor.
    addReloadInhibitor: (predicate) => {
      reloadInhibitors.push(predicate);
    },

    // Removes a reload inhibitor.
    removeReloadInhibitor: (predicate) => {
      reloadInhibitors.splice(
        reloadInhibitors.find((p) => p === predicate),
        1
      );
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
  let reloadInhibitors = [];
  window.addEventListener("load", () => {
    if (location.hostname == "localhost" || location.hostname == "0.0.0.0") {
      var source = new EventSource("/reload");
      // Meta data booleans may arrive as strings.
      const banner = String(meta["compiling-banner"]) !== "false";
      source.onmessage = function (event) {
        if (event.data.startsWith("compiling!")) {
          if (banner) showCompilingBanner();
        } else if (event.data.startsWith("reload!")) {
          hideCompilingBanner();
          console.log("Reload requested.");
          let reload = reloadInhibitors.reduce((a, p) => a && p(), true);
          if (reload) {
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
