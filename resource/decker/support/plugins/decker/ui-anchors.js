/**
 * Offers anchors in the corners and at the bottom center of the viewport,
 * where other plugins place their buttons.
 *
 * Plugins add their interactive elements to the DOM in arbitrary order. To
 * keep a sensible tab order, they place buttons into these anchors instead:
 *
 *   Reveal.getPlugin("ui-anchors").placeButton(button, "TOP_LEFT");
 *
 * Positions: TOP_LEFT, TOP_RIGHT, BOTTOM_LEFT, BOTTOM_CENTER and BOTTOM_RIGHT
 * (the latter is above Reveal's navigation controls). The look of the anchors
 * and their buttons is set in ui-anchors.css.
 */

// anchor divs by position, created in init()
const anchors = {};

function createAnchor(position) {
  const div = document.createElement("div");
  div.classList.add(position.toLowerCase().replace("_", "-") + "-anchor");
  div.classList.add("decker-anchor");
  anchors[position] = div;
  return div;
}

function placeButton(button, position) {
  const anchor = anchors[position];
  if (!anchor) {
    console.error(`[ui-anchors] No anchor named "${position}".`);
    return;
  }
  anchor.appendChild(button);
}

const Plugin = {
  id: "ui-anchors",
  placeButton,
  init(reveal) {
    const viewport = reveal.getViewportElement();
    // top anchors first and bottom anchors last in the tab order
    viewport.prepend(createAnchor("TOP_LEFT"), createAnchor("TOP_RIGHT"));
    viewport.append(
      createAnchor("BOTTOM_LEFT"),
      createAnchor("BOTTOM_CENTER"),
      createAnchor("BOTTOM_RIGHT")
    );
  }
};

export default Plugin;
