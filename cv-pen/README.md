# cv-pen

The script behind the plain CV at [blockscope.com/cv](https://blockscope.com/cv):
the red-pen annotations the PDF draws with TikZ, the braces for the language
spans in the left margin, the repeat-client arrows in the right margin and
the footnote, drawn as SVG on the web page with
[Datastar](https://data-star.dev).

The page works without it: the entries then show the parentheticals the
annotations replace, such as "(repeat client)". With it, Datastar evaluates
the `data-*` attributes of the `<svg class="pen">` overlay at the end of
`../static/cv.md`:

- `data-init` and `data-on:resize__window` call `pen.layout(el)`, which
  measures the entries and sets the `$pen` signal, one record per
  annotation. `data-init` lays out again on `document.fonts.ready`, since
  the footnote's star is placed by the label's width in the handwriting.
- `data-attr:d`, `data-attr:transform` and `data-attr:stroke-width` on the
  paths and labels bind to that signal.
- `data-class:has-pen` on `#content-cv` (in `templates/cv.html`) switches the
  parentheticals off and the overlay on.

`pen.draw(svg, classes)` does the same without Datastar, applying the fields
named by `data-pen` attributes; the Gleam CV uses it for the arrows alone.

Each `<g>` in the overlay is one annotation: `data-key` names it and
`data-from`, `data-to` (entry `data-id`s), `data-lane` and
`data-seed` place it. The seed fixes the wobble, so each stroke differs from
the others but every load draws it the same. The geometry is `pen.mjs`, a
port of `\langbrace`, `\again`, `\penstar` and `\pennote` from
`__cv/cv-pdj.sty` in the job-prospects repo.

Datastar v1.0.5 is vendored in `vendor/datastar.js` (MIT) because the npm
package lags the releases. The handwriting is Kalam Bold under the OFL,
served from `../font/` as a WOFF2 subset of Basic Latin and the usual
punctuation (13 KB in place of the 460 KB file). To remake it from the
[Google Fonts TTF](https://github.com/google/fonts/tree/main/ofl/kalam):

```sh
uvx --from fonttools --with brotli pyftsubset Kalam-Bold.ttf \
  --unicodes="U+0020-007E,U+00A0,U+2013,U+2014,U+2018,U+2019,U+201C,U+201D" \
  --layout-features='*' --flavor=woff2 --output-file=font/Kalam-Bold-latin.woff2
```

## Building

From the site repo root:

```sh
pnpm run cv:pen   # esbuild entry.mjs to ../js/cv-pen.js
```

`js/` is not committed. Run the build before `stack exec site build`.
