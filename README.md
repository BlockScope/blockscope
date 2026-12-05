# Block Scope

### Styling

```
> pnpm run style

> blockscope@ style /Users/pdejoux/dev/hakyll/blockscope
> sass app.sass:css/app.css --load-path ./node_modules
```

### The interactive CV

The CV at `/cv` is plain HTML from `static/cv.md`. Its interactive variants
are the same page with a script added, one per language, at `/cv/<name>`
(see `cvVariants` in `site.hs`). The first is Gleam, in `cv-gleam/`, compiled
to JavaScript and bundled into `js/cv-gleam.js`:

```
> pnpm run cv:gleam
```

The plain CV at `/cv` has its own script, `cv-pen/`, which draws the red-pen
annotations of the PDF with Datastar, bundled into `js/cv-pen.js`:

```
> pnpm run cv:pen
```

Run both before `stack exec site build`, as `js/` is not committed. The timeline
markup the Gleam script works on is generated in the job-prospects repo by
`scripts/cv_timeline.py --format html`.

### Watching

```
> stack exec site watch
Listening on http://127.0.0.1:8000
Initialising...
  Creating store...
  Creating provider...
  Running rules...
Checking for out-of-date items
Compiling
...
Success
```

### Cleaning

```
> stack exec site clean
Removing _site...
Removing _cache...
Removing _cache/tmp...
```

### Building

```
> stack exec site build
Initialising...
  Creating store...
  Creating provider...
  Running rules...
Checking for out-of-date items
Compiling
...
Success
```

### Deploying

```
> git checkout develop
... (make changes and commit on develop)
> stack exec site clean
> pnpm run style
> stack exec site build
> git checkout master
> cp -a _site/. .
... (commit changes brought over from develop via copy from _site onto master)
> git push
```
