// A small red banner at the top of the page that is shown while the
// development server recompiles the documents.

const id = "decker-compiling-banner";

export function showCompilingBanner() {
  if (document.getElementById(id)) return;
  const banner = document.createElement("div");
  banner.id = id;
  banner.textContent = "compiling ...";
  Object.assign(banner.style, {
    position: "fixed",
    top: "0",
    left: "0",
    right: "0",
    zIndex: "2147483647",
    padding: "2px 0",
    background: "#c00",
    color: "white",
    font: "bold 12px/1.2 sans-serif",
    textAlign: "center",
    pointerEvents: "none",
  });
  document.body.appendChild(banner);
}

export function hideCompilingBanner() {
  document.getElementById(id)?.remove();
}
