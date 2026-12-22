# Changelog

## vizier 0.8.0

- **Breaking change for graph overlays.** Replace
  `prepare_overlay(xy, list(edges = edges, route = "hammer"))` and
  inline Hammer lists with `h <- prepare_overlay(xy, edges)` and
  `overlays = h`. Use
  `restyle_overlay(h, alpha = "weight", alpha_bins = 4L)` to change
  opacity without routing again. Print `h` to see its settings. In
  Plotly, replace `overlays = list(edges = edges, mode = "incident")`
  with `overlays = edges, overlay_mode = "incident"`.

- Plotly preserves category colors when labels contain newlines. Set
  `NA_color` to show missing values or `show_axes = FALSE` to hide the
  axes.

- `cex` now scales text in ggplot2 and Plotly. The defaults are 3.87 mm
  and 12 pixels respectively. ggplot2 hides missing points quietly and
  leaves the legend title blank. Set one with
  `ggplot2::labs(colour = "Species")`.

- Numeric scales now sample the full range of longer fixed palettes. For
  the first colors of a discrete paletteer palette, append `::d` to its
  name.

- The default categorical and row colors move pale grey to the end. Set
  `color_scheme = "Polychrome 36"` to reproduce the previous order.

- Logical vectors map to two categories. Unsupported vectors raise an
  error. A data frame without a suitable color column warns before
  coloring by row.

- Numeric strings such as `"1"` and `"9"` are category labels. A named
  palette on a direct factor or character vector also maps labels that
  are color names. Data-frame inference skips empty factors and unique
  identifiers, and `verbose = TRUE` reports the column choice. Empty
  labels count as missing.

- Literal factor colors now keep their transparency and missing-color
  replacements. Plotly respects R color names and embedded alpha, hides
  marks with missing colors (including values outside unclipped limits),
  and draws edges under decimal-comma settings.

- Palette functions must return the requested number of colors. Sparse
  graphs must have finite off-diagonal weights.

- Hammer keeps a single edge straight and coincident endpoints fixed. To
  reduce detours on short edges, each sample can move at most a quarter
  of the endpoint distance from its straight-line position. Prepare
  saved overlays again to get the new paths. Drawing prepared overlays
  and selecting ranks use less memory.

- Hammer edge bundling now runs in vizier, uses less memory and no
  longer requires igraph or edgebundle. Building vizier from source
  requires a C++17 compiler.

- To prepare graphs in parallel, add `n_threads = 4L` to
  [`prepare_overlay()`](https://jlmelville.github.io/vizier/reference/prepare_overlay.md).
  On large graphs, workers pick up more paths as they finish. Thread
  counts produce the same paths. On graphs with at least 20,000 edges,
  caching the gradient coefficients can introduce rounding differences
  from earlier versions.

- Hammer overlays now default to `quality = "auto"`. On graphs with at
  least 20,000 distinct edges, paths can share the first eight rounds if
  each representative covers at least three edges on average. Set
  `quality = "full"` to route each edge individually throughout.
  Preparation now reuses each representative’s bend and skips sorting
  edges already in sparse matrix order.

## vizier 0.7.0

- Draw graph edges behind the points in
  [`embed_plot()`](https://jlmelville.github.io/vizier/reference/embed_plot.md),
  [`embed_ggplot()`](https://jlmelville.github.io/vizier/reference/embed_ggplot.md),
  or
  [`embed_plotly()`](https://jlmelville.github.io/vizier/reference/embed_plotly.md).
  Use
  [`embed_edges()`](https://jlmelville.github.io/vizier/reference/embed_edges.md)
  to get an edge table from ranked neighbors or a fitted sparse graph,
  then pass the table to `overlays`.
- In
  [`embed_plotly()`](https://jlmelville.github.io/vizier/reference/embed_plotly.md),
  use `overlays = list(edges = edges, mode = "incident")` to show the
  edges attached to whichever point you click.
- Use
  [`prepare_overlay()`](https://jlmelville.github.io/vizier/reference/prepare_overlay.md)
  to bundle the edges once and draw the same Hammer paths in all three
  plots. To draw weighted paths with at most four Plotly line traces,
  set `alpha_bins = 4L` on the copy you pass to Plotly.

## vizier 0.6.2

- Added `fixed_aspect` to all three renderers to preserve equal physical
  X/Y units with caller-supplied coordinate limits. Existing defaults
  and `equal_axes = TRUE` behavior are unchanged.
- [`embed_plot()`](https://jlmelville.github.io/vizier/reference/embed_plot.md)
  now accepts `pch` as a single point symbol or one symbol per
  observation, defaulting to `20`. Use the full `pc_axes` argument name:
  the abbreviation `pc` is now ambiguous with `pch`.
- Fixed numeric coloring with `num_colors = NULL` or `num_colors = 1` in
  [`embed_plot()`](https://jlmelville.github.io/vizier/reference/embed_plot.md),
  [`embed_ggplot()`](https://jlmelville.github.io/vizier/reference/embed_ggplot.md),
  and
  [`embed_plotly()`](https://jlmelville.github.io/vizier/reference/embed_plotly.md).
- Automatic color selection from data frames now skips all-missing color
  columns and finds suitable character columns even when a later column
  contains identifiers.
- Named palettes no longer require colors for unused factor levels.
  Generated palettes keep the same color assignments when levels are
  unused.
- [`embed_ggplot()`](https://jlmelville.github.io/vizier/reference/embed_ggplot.md)
  now scales existing color transparency with `alpha_scale`, and
  [`embed_plotly()`](https://jlmelville.github.io/vizier/reference/embed_plotly.md)
  applies `alpha_scale` to text labels. Palette interpolation also
  preserves transparency.

## vizier 0.6.1

*July 17 2026*:

- After many years, ggplot2 support is back via
  [`embed_ggplot()`](https://jlmelville.github.io/vizier/reference/embed_ggplot.md).
- numeric color vectors now default to a sequential HCL Viridis palette.
  Categorical and no-input row colors use the built-in `Polychrome 36`
  palette when available, with an HCL Dynamic fallback.
- fix for a bug with `rev = TRUE`, where the wrong color could be
  assigned to an observation.
- minor fixes for some `top` corner cases (e.g. ties, missing data).
- `equal_axes = TRUE` now also preserves equal physical X/Y units in
  base and Plotly output.
- Plotly numeric scales retain their native continuous colorbar.
- fix regression where Plotly tooltip content showed literal input
  colors.
- text labels work with numeric values.

*July 4 2026*: use the `Polychrome 36` palette as the default
categorical palette. This will prevent the default categorical palettes
changing color when you don’t set the seed right before calling
`embed_plot`.

## vizier 0.6.0

*July 2 2026*: General housekeeping and fixed some palette bugs. Plotly
support stopped working at some point probably due to the palette bugs,
but is now working again. However, it is now an optional dependency, so
`install.packages("plotly")` if you want to use it.

## vizier 0.5.4

*November 25 2023*: use
[Polychrome](https://cran.r-project.org/package=Polychrome) to generate
default color schemes for categorical data.

## vizier 0.4.2

*September 6 2020*: fix `alpha_scale` with `embed_plotly`. Also, new
parameter: `limits` for `embed_plotly`.

## vizier 0.4.0

*August 26 2020*: version 0.4 includes the following improvements and
fixes:

- Fixed bug where using recent versions of
  [paletteer](https://cran.r-project.org/package=paletteer) for choosing
  the color scheme was broken.
- The [turbo
  colormap](https://ai.googleblog.com/2019/08/turbo-improved-rainbow-colormap-for.html)
  (based on a [github
  gist](https://gist.github.com/jlmelville/be981e2f36485d8ef9616aef60fd52ab))
  has been added as the `turbo` function.
- New argument `rev` to reverse the ordering of the colors in the
  palette. This is useful when comparing `turbo` with other rainbow
  palettes because `turbo` goes from blue to red.
- For the [new color palettes in R
  4.0](https://developer.r-project.org/Blog/public/2019/11/21/a-new-palette-for-r/index.html),
  you can pass them by name, e.g. `color_scheme = "Okabe-Ito"`.
- `colorRampPalette` is only used if you need to interpolate the palette
  (i.e. if you ask for more colors than exist in the palette). Colors
  will now be returned in the order they appear in the palette.

## vizier 0.2.0

*September 27 2018*: Color schemes with `embed_plotly` were badly messed
up. This is now fixed. You now also have control over whether to
interpolate a discrete palette.

## vizier 0.0.0.9000

*August 10 2018*: Last MIT-licensed version. Future versions will be GPL
3+.
