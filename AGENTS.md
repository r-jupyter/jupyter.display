# AGENTS.md

Instructions for coding agents and contributors.

## What this is

The R package `jupyter.display`: rich representations of everyday R values
in Jupyter notebooks, through the
[xeus-r](https://github.com/jupyter-xeus/xeus-r) kernel. They are methods of
[hera](https://github.com/r-jupyter/hera)'s generics, `mime_bundle()` and
`mime_types()`, in standard MIME types that frontends render without an
extension.

- `R/tags.R`: htmltools tags, as a standalone page with their HTML
  dependencies inlined.
- `R/display_methods.R`: `display_methods()`, the classes represented, and
  the contract for adding one (in its documentation). A test checks it
  against the methods registered.
- `R/providers.R`: representations that other packages offer
  (`display_provide()`), the choice among them (`display_use()`), and
  `provider_in_use()`, which every method asks.
- `R/settings.R`: turning classes on or off, by class or group, and the
  options of representations (`display_options()`), which each group declares
  in `representations`, with their defaults and checks.
- `R/tables.R`: data frames, tibbles and matrices as HTML tables, opt-in.
- `R/frontend.R`: the session comm of the display protocol, for frontends
  with the optional extension
  [jupyterlab-r-display](https://github.com/r-jupyter/jupyterlab-r-display),
  which defines it in its PROTOCOL.md: the catalogue of classes and their
  settings, sent after each top-level expression that changed it, and the
  settings frontends change. Opened when the package loads, only for
  frontends that announce the protocol.

## Build and check

```r
devtools::document()
devtools::test()
devtools::check()
```

Format with [Air](https://posit-dev.github.io/air/) (`air format .`); CI
checks it. Run R with `LANGUAGE=en`, so that messages are in English.

## Invariants

- The extension is optional: outputs never depend on it, and R behaves the
  same without it. What a frontend changes, the `display_*()` functions
  could change too, and nothing else.
- The kernel reads comm messages with jsonlite's simplification: arrays of
  objects arrive as data frames, and `null` as a missing field. The
  protocol never gives `null` a meaning.

- hera has the generics and shows values (`display()`); this package only
  has methods. It never calls the kernel itself, and uses it only through
  hera's exported functions. Tests use `hera::local_mock_kernel()`.
- `text/plain` is hera's default representation, reached with
  `NextMethod()`: what the kernel or `print()` writes. Only richer types are
  added here.
- Methods compute only the MIME types they are asked for (`mimetypes`).
- Methods that change how values of R's own classes show, such as data
  frames, are opt-in: on when the package is attached, or by
  `display_enable()`, never because another package loaded it.
- Each class can be turned off on its own, with `display_disable()`, and the
  methods ask `provider_in_use(<class>, x)`, `NULL` when it is off. The settings are functions, and
  the one option, `jupyter.display`, turns them all off. Each class has a
  row in `display_methods()`, in a group (`representations`).
- One method per class: other packages never register theirs for a class
  they don't own, they provide a representation. Loading one changes
  nothing for the classes represented here, until the user chooses it.
- Text from values is escaped before it goes into HTML.
- It must load and work outside a kernel.
- `R (>= 4.6.0)` in DESCRIPTION and the oldest R in
  `.github/workflows/R-CMD-check.yaml` change together.

## The website

https://paon.science/jupyter.display/, built by pkgdown with the
r-jupyter template, [jupyter.pkgdown](https://github.com/r-jupyter/jupyter.pkgdown),
and published by the pkgdown workflow from main. `_pkgdown.yml` holds only
what is this package's own: its URL, reference sections and articles.
