# Changelog

## vizier 0.8.0

### Graph overlays

- **Breaking change.** Replace
  `prepare_overlay(xy, list(edges = edges, route = "hammer"))` with
  `h <- prepare_overlay(xy, edges)`. Use `overlays = h` in place of an
  inline list. In
  [`embed_plotly()`](https://jlmelville.github.io/vizier/reference/embed_plotly.md),
  replace `overlays = list(edges = edges, mode = "incident")` with
  `overlays = edges, overlay_mode = "incident"`.
- Print `h` to see its settings. If `edges` has a `weight` column,
  `restyle_overlay(h, alpha = "weight", alpha_bins = 4L)` returns a copy
  with four opacity levels and the same paths.
- Hammer bundling uses less memory and no longer needs igraph or
  edgebundle. Building vizier from source requires a C++17 compiler.
- [`prepare_overlay()`](https://jlmelville.github.io/vizier/reference/prepare_overlay.md)
  can run in parallel (e.g. `n_threads = 4L`) without changing the
  paths. With at least 20,000 distinct edges, the default
  `quality = "auto"` can group edges. Use `quality = "full"` to route
  each edge individually.
- Hammer limits detours on short edges and keeps a lone edge straight.
  Large graphs may also show rounding differences. Run
  [`prepare_overlay()`](https://jlmelville.github.io/vizier/reference/prepare_overlay.md)
  again to update saved paths.
- Sparse graphs require finite off-diagonal weights.

### Colors

- Numeric scales now sample the full range of longer fixed palettes.
  Append `::d` to a discrete paletteer name to take the first colors as
  before.
- Pale grey now comes last in the default palette for categories and
  rows. Use `color_scheme = "Polychrome 36"` for the original order.
- Logical vectors and numeric strings like `"1"` are categorical. Empty
  labels count as missing. To use color names as labels, supply the
  vector directly with a named `color_scheme`.
- Factors of literal colors now respect transparency and `NA_color`.
- For data frames, vizier skips empty factors and unique character
  identifiers. `verbose = TRUE` reports the chosen column. If none
  qualifies, vizier warns and colors by row.
- Unsupported `x` vectors and palette functions that return the wrong
  number of colors now give an error.

### Plotting

- In
  [`embed_plot()`](https://jlmelville.github.io/vizier/reference/embed_plot.md),
  set `legend = "topright"` to label the category colors. The legend is
  off by default.
- `cex` now scales the default text size in ggplot2 (3.87 mm) and Plotly
  (12 pixels).
- [`embed_ggplot()`](https://jlmelville.github.io/vizier/reference/embed_ggplot.md)
  requires ggplot2 3.4.0 or later. The legend title is blank by default.
  Missing colors no longer cause warnings.
- [`embed_plotly()`](https://jlmelville.github.io/vizier/reference/embed_plotly.md)
  now accepts `show_axes = FALSE` to hide the axes and `NA_color` to
  show points or labels with missing colors. Values outside `limits`
  stay hidden when `clip_limit_values = FALSE`.
- Plotly now handles R color names, transparency, newlines in category
  labels and edge colors on systems that use a decimal comma.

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
