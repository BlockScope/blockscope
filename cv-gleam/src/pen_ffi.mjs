// The pen geometry of the PDF's annotations, from cv-pen/pen.mjs, which the
// cv:gleam build aliases as "pen". On screen only the right-hand annotations
// are drawn, the repeat-client arrows and their footnote; the language
// braces of the left margin are drawn for print, when asked.
import { draw } from "pen";

export function draw_pen(root, braces) {
  const svg = root.querySelector("svg.pen");
  if (!svg) return;
  const only = ["pen-arrow", "pen-note"];
  draw(svg, braces ? ["pen-brace", ...only] : only);
}

// The footnote's star sits where the label's text begins, measured in the
// handwriting font, so draw again once the fonts are in.
export function on_fonts(f) {
  document.fonts.ready.then(f);
}

export function on_resize(f) {
  let timer;
  window.addEventListener("resize", () => {
    clearTimeout(timer);
    timer = setTimeout(f, 100);
  });
}

// Printing lays the page out again at the paper's width, so the pen must be
// measured again for it, and the braces decided by the media in force:
// beforeprint fires before the print styles are in, the media query's change
// once they are, so the later call wins, and afterprint restores the screen.
// Browsers differ in which they fire, so all three are listened for; drawing
// twice is harmless. A resize fired by the change of width redraws too, by
// the same rule.
export function on_print(f) {
  window.matchMedia("print").addEventListener("change", f);
  window.addEventListener("beforeprint", f);
  window.addEventListener("afterprint", f);
}

export function is_printing() {
  return window.matchMedia("print").matches;
}
