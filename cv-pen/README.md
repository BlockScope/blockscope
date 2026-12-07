# cv-pen

The geometry of the red-pen annotations on the CV at
[blockscope.com/cv](https://blockscope.com/cv): the braces for the language
spans in the left margin, the repeat-client arrows in the right margin and
the footnote, which the PDF draws with TikZ and the web page draws as SVG.
`pen.mjs` is a port of `\langbrace`, `\again`, `\penstar` and `\pennote`
from `__cv/cv-pdj.sty` in the job-prospects repo, and is used by the Gleam
script in `../cv-gleam/`, whose build aliases it as `pen`.

The overlay is the `<svg class="pen">` at the end of `../static/cv.md`. Each
`<g>` in it is one annotation: `data-key` names it and `data-from`,
`data-to` (entry `data-id`s), `data-lane` and `data-seed` place it. The seed
fixes the wobble, so each stroke differs from the others but every load
draws it the same. Each path and label carries a `data-pen` naming the field
it takes: `d`, `head` or `star` for a path's data and `t` for a label's
transform.

- `layout(svg)` measures the entries and returns one record per annotation,
  leaving out any whose entries a filter has hidden.
- `draw(svg, classes)` lays out and applies the fields to the groups with one
  of the given classes, hiding the rest. The script draws the arrows and the
  footnote on screen and adds the braces for print.

The handwriting is Kalam Bold under the OFL, served from `../font/` as a
WOFF2 subset of Basic Latin and the usual punctuation (13 KB in place of the
460 KB file). To remake it from the
[Google Fonts TTF](https://github.com/google/fonts/tree/main/ofl/kalam):

```sh
uvx --from fonttools --with brotli pyftsubset Kalam-Bold.ttf \
  --unicodes="U+0020-007E,U+00A0,U+2013,U+2014,U+2018,U+2019,U+201C,U+201D" \
  --layout-features='*' --flavor=woff2 --output-file=font/Kalam-Bold-latin.woff2
```
