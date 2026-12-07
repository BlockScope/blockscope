// The pen annotations of the plain CV at /cv: the hand-drawn braces beside
// the entries, the repeat-client arrows and the footnote that the PDF draws
// with TikZ, here as SVG paths measured against the entries on the page.
//
// Datastar does the binding. The overlay <svg class="pen"> holds one <g> per
// annotation, with data-key naming it and data-from, data-to, data-lane,
// data-seed and, for the footnote, data-for saying where it goes and what it
// belongs to. `pen.layout(svg)` reads those
// and returns, per key, the path data and label transform, which data-attr
// puts on the <path> and <text> inside the group. Each seed fixes the wobble
// of its stroke, so every load draws the same hand.
//
// Geometry follows __cv/cv-pdj.sty in job-prospects: the same angles and
// offsets, in "mm" scaled to the web type, with y flipped for SVG.

const U = 4.5; // px per mm of the TikZ drawing

// mulberry32: a small seeded generator, enough for a wobble.
function rng(seed) {
  let a = seed >>> 0;
  return () => {
    a = (a + 0x6d2b79f5) >>> 0;
    let t = a;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

const rad = (d) => (d * Math.PI) / 180;
const fmt = (p) => `${p[0].toFixed(1)},${p[1].toFixed(1)}`;
// A point d px from p at a TikZ angle, degrees anticlockwise from east.
const polar = (p, a, d) => [p[0] + d * Math.cos(rad(a)), p[1] - d * Math.sin(rad(a))];
// A TikZ offset in mm, y up.
const add = (p, dx, dy) => [p[0] + dx * U, p[1] - dy * U];
const M = (p) => `M${fmt(p)}`;
const L = (p) => `L${fmt(p)}`;
// TikZ `to[out=a, in=b, looseness=l]` from p0 to p1, as a cubic Bézier.
function to(p0, a, b, p1, l = 1) {
  const d = Math.hypot(p1[0] - p0[0], p1[1] - p0[1]) * 0.3915 * l;
  return `C${fmt(polar(p0, a, d))} ${fmt(polar(p1, b, d))} ${fmt(p1)}`;
}

// A brace spanning y from top to bot, its hooks reaching toward the text
// edge at x, with a handwritten label along its tip. See \langbrace.
function brace(top, bot, x, seed) {
  const r = rng(seed);
  const hook = 0.3 + 0.6 * r(); // mm the curled ends reach toward the text
  const tipd = 2.4 + 1.0 * r(); // mm the tip reaches into the margin
  const tiph = 1.6 + 1.6 * r(); // mm half-height of the tip
  const tipat = 0.4 + 0.2 * r(); // where along the span the tip sits
  const bowa = 4 + 8 * r(); // degrees the spine bows outward
  const enda = 10 + 12 * r(); // degrees the curled ends turn past level
  const tipa = 6 + 10 * r(); // degrees above level the strokes enter the tip
  const loose = 0.9 + 0.4 * r();
  const lw = 1.2 + 0.4 * r();
  const tilt = -4 + 8 * r();
  const T = [x, top];
  const B = [x, bot];
  const mid = [x, top + tipat * (bot - top)];
  const d = [
    M(add(T, hook, 0.3)),
    to(add(T, hook, 0.3), 180 + enda, 90, add(T, -1.3, -2), loose),
    to(add(T, -1.3, -2), 270 - bowa, 90 + bowa, add(mid, -1.3, tiph), 1),
    to(add(mid, -1.3, tiph), 270, tipa, add(mid, -tipd, 0), 1.1),
    M(add(mid, -tipd, 0)),
    to(add(mid, -tipd, 0), -tipa, 90, add(mid, -1.3, -tiph), 1.1),
    to(add(mid, -1.3, -tiph), 270 - bowa, 90 + bowa, add(B, -1.3, 2), 1),
    to(add(B, -1.3, 2), 270, 180 - enda, add(B, hook, -0.3), loose),
  ].join(' ');
  const lp = add(mid, -tipd - 0.8, 0);
  return { d, lw, t: `translate(${fmt(lp)}) rotate(${(-90 + tilt).toFixed(1)})` };
}

// Three pen strokes crossing at c. See \penstar.
function star(c, r) {
  const turn = -8 + 16 * r();
  const len = (0.9 + 0.3 * r()) * U;
  return [90, 30, 150]
    .map((a) => `${M(polar(c, a + turn, len))} ${L(polar(c, a + turn + 180, len))}`)
    .join(' ');
}

// An arrow in the right margin curling up from y1 to y2 at x, with a
// two-line label, a star, or neither: only the first repeat-client arrow is
// labelled, the rest repeat the shape. See \again.
function arrow(y1, y2, x, seed, labelled, starred) {
  const r = rng(seed);
  const bow = 2.5 + 1.5 * r(); // mm the arc reaches into the margin
  const heada = 25 + 15 * r(); // degrees the arrowhead opens
  const headl = 1.4 + 0.5 * r(); // mm length of the arrowhead strokes
  const tilt = -6 + 12 * r(); // degrees of tilt of the label
  const lw = 1.0 + 0.35 * r();
  const F = [x, y1];
  const T = [x, y2];
  const mid = [x + bow * U, (y1 + y2) / 2];
  const d = [M(F), to(F, 0, 270, mid, 1.1), to(mid, 90, 0, T, 1.1)].join(' ');
  const head = [M(polar(T, heada, headl * U)), L(T), L(polar(T, -heada, headl * U))].join(' ');
  const out = { d, head, lw };
  if (labelled) {
    out.t = `translate(${fmt(add(mid, 0.6, 0))}) rotate(${tilt.toFixed(1)})`;
  } else if (starred) {
    out.star = star(add(mid, 1.8, 0), r);
  }
  return out;
}

// A handwritten footnote under the list, right-aligned in the margin, with
// a star before it. See \pennote.
function note(x, y, width, seed) {
  const r = rng(seed);
  const tilt = -3 + 6 * r();
  const lw = 1.0 + 0.35 * r();
  const start = [x - width, y];
  return {
    lw,
    t: `translate(${fmt([x, y])}) rotate(${tilt.toFixed(1)})`,
    star: star(add(start, -1.4, 0.6), r),
  };
}

// Measure the entries and lay out every annotation in the overlay.
export function layout(svg) {
  const root = svg.closest('#content-cv');
  if (!root) return {};
  const rb = root.getBoundingClientRect();
  svg.setAttribute('viewBox', `0 0 ${rb.width} ${rb.height}`);
  const rel = (b) => ({
    top: b.top - rb.top,
    bottom: b.bottom - rb.top,
    left: b.left - rb.left,
    right: b.right - rb.left,
  });
  // An entry's box, or null when there is none or a filter has hidden it.
  const entry = (id) => {
    const li = root.querySelector(`li[data-id="${id}"]`);
    if (!li || li.offsetParent === null) return null;
    const b = rel(li.getBoundingClientRect());
    b.line = parseFloat(getComputedStyle(li).lineHeight) || 24;
    return b;
  };
  // The text edges: the hanging markers on the left, the list on the right,
  // taken from a list still showing when a filter has hidden a section.
  const showing = (el) => el.offsetParent !== null;
  const first = [...root.querySelectorAll('div.work-history li[data-id] > span')].find(showing);
  const ul = [...root.querySelectorAll('div.work-history ul')].find(showing);
  if (!first || !ul) return {};
  const left = rel(first.getBoundingClientRect()).left;
  const right = rel(ul.getBoundingClientRect()).right;

  const out = { ok: true };
  for (const g of svg.querySelectorAll('g[data-key]')) {
    const key = g.dataset.key;
    const seed = parseInt(g.dataset.seed || '1', 10);
    if (g.classList.contains('pen-brace')) {
      const a = entry(g.dataset.from);
      const b = entry(g.dataset.to);
      if (!a || !b) continue;
      // The outer lane clears the inner braces' labels, which reach about
      // 7.5mm beyond their lane at the screen's label size of 0.85rem, and
      // less where the handwriting is smaller, as in print.
      const label = g.querySelector('text');
      const size = label ? parseFloat(getComputedStyle(label).fontSize) / 13.6 : 1;
      const lane = g.dataset.lane === '2' ? 3.5 + 7.5 * size : 3.5;
      out[key] = brace(a.top + 0.5 * U, b.bottom - 0.4 * U, left - lane * U, seed);
    } else if (g.classList.contains('pen-arrow')) {
      const a = entry(g.dataset.from);
      const b = entry(g.dataset.to);
      if (!a || !b) continue;
      const x = right + 2.5 * U;
      const labelled = g.querySelector('text') !== null;
      const starred = g.querySelector('[data-pen="star"]') !== null;
      if (g.dataset.from === g.dataset.to) {
        const c = a.top + 0.5 * a.line;
        out[key] = arrow(c + 1.8 * U, c - 1.8 * U, x, seed, labelled, starred);
      } else {
        out[key] = arrow(a.top + 0.5 * a.line, b.top + 0.5 * b.line, x, seed, labelled, starred);
      }
    } else if (g.classList.contains('pen-note')) {
      // Only while the annotation it footnotes is drawn, and then under the
      // last entry still showing, above the Earlier line.
      if (g.dataset.for && !out[g.dataset.for]) continue;
      const shown = [...root.querySelectorAll('div.work-history li[data-id]')]
        .filter((li) => li.offsetParent !== null);
      const a = shown.length ? entry(shown[shown.length - 1].dataset.id) : null;
      // The Earlier line bounds it below, or the list itself when a filter
      // has hidden that line too.
      const earlier = root.querySelector('.work-earlier');
      const next = earlier && showing(earlier) ? earlier : ul;
      if (!a) continue;
      const gap = earlier === next ? rel(next.getBoundingClientRect()).top : a.bottom + 1.5 * a.line;
      const text = g.querySelector('text');
      const width = text ? text.getComputedTextLength() : 0;
      out[key] = note(right + 14 * U, (a.bottom + gap) / 2 + 0.35 * a.line * 0.6, width, seed);
    }
  }
  return out;
}

// Lay out and apply, for a page without Datastar: each element with a
// data-pen names the field it takes, `d`, `head` or `star` for a path's data
// and `t` for a label's transform. Only the groups with one of the given
// classes are drawn; the rest are left blank. A group whose entries are
// hidden is hidden with them.
export function draw(svg, only) {
  const out = layout(svg);
  for (const g of svg.querySelectorAll('g[data-key]')) {
    const wanted = !only || only.some((c) => g.classList.contains(c));
    const r = wanted && out[g.dataset.key];
    g.style.display = r ? '' : 'none';
    if (!r) continue;
    for (const el of g.querySelectorAll('[data-pen]')) {
      const value = r && r[el.dataset.pen];
      const attr = el.tagName === 'text' ? 'transform' : 'd';
      if (value) {
        el.setAttribute(attr, value);
        if (attr === 'd') el.setAttribute('stroke-width', r.lw);
      } else {
        el.removeAttribute(attr);
      }
    }
  }
  return out;
}
