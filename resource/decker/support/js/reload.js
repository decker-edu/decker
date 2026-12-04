import { showCompilingBanner, hideCompilingBanner } from "./compiling-banner.js";

if (location.hostname == "localhost" || location.hostname == "0.0.0.0") {
  // Set from the `compiling-banner` meta value by the server-side renderer.
  const banner = document.documentElement.dataset.compilingBanner !== "false";
  let source = new EventSource("/reload");
  source.onmessage = function (event) {
    if (event.data.startsWith("compiling!")) {
      if (banner) showCompilingBanner();
    } else if (event.data.startsWith("reload!")) {
      hideCompilingBanner();
      window.location.reload();
    }
  };
}
