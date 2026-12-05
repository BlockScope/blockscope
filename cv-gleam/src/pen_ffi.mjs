// The pen geometry shared with the plain CV, from cv-pen/pen.mjs, which the
// cv:gleam build aliases as "pen". Only the right-hand annotations are drawn
// here, the repeat-client arrows and their footnote; the language braces are
// left to the tags.
import { draw } from "pen";

export function draw_arrows(root) {
  const svg = root.querySelector("svg.pen");
  if (svg) draw(svg, ["pen-arrow", "pen-note"]);
}

export function on_resize(f) {
  let timer;
  window.addEventListener("resize", () => {
    clearTimeout(timer);
    timer = setTimeout(f, 100);
  });
}
