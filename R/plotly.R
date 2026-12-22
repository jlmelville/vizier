#' Embedding Plot Using the JavaScript Library Plotly
#'
#' Plots the embedded coordinates, with each point colored by a specified
#' color, using Plotly.
#'
#' Printing the widget displays the plot in a web browser or the RStudio
#' Viewer pane.
#'
#' More information on plotly is available at its website,
#' <https://plotly.com/r/>.
#'
#' @details
#' See [embed_plot()] for color selection and palette options. Numeric markers
#' use an interpolated scale and an optional colorbar. Numeric text uses the
#' palette colors directly without a colorbar. By default, missing colors hide
#' points and labels while retaining the coordinate extent and graph edges.
#' Use `NA_color` to display those points or labels in a replacement color.
#'
#' To try WebGL for a large scatter plot, pass the widget to
#' `plotly::toWebGL()`. For example, `plotly::toWebGL(embed_plotly(xy, x))`
#' converts the marker traces. This requires browser support for WebGL.
#'
#' @inheritParams embed_plot
#' @param clip_limit_values If `TRUE` (the default) and `limits` is provided,
#'   then any value that lies outside the `limits` is clipped to the limiting
#'   values. If `tooltip = NULL` then the original values will be preserved in
#'   the tooltip. If `clip_limit_values = FALSE`, then values outside the
#'   `limits` will be hidden even when `NA_color` is set.
#' @param cex Size multiplier for points (6 pixels) or text (12 pixels).
#' @param text Vector of label text to display instead of a point, including for
#'   numeric color scales. If the labels are long or the data set is large, this
#'   is unlikely to be very legible, but is occasionally useful.
#' @param overlays Optional edge table from [embed_edges()] or a data frame
#'   with original row IDs in `from` and `to`. A table draws all its pairs.
#'   Supply `list(edges = table, mode = "incident")` to start with points
#'   only. Click a point or text label to show its incoming and outgoing
#'   edges. Each click replaces the previous neighborhood. Clicking an
#'   isolated point clears the lines. Reciprocal pairs draw once. The
#'   standalone widget carries the adjacency index and endpoint coordinates.
#'   For a bundled overview, supply a Hammer specification or a prepared
#'   object from [prepare_overlay()]. Set its `alpha_bins` to bound the number
#'   of edge traces.
#' @param tooltip Vector of tooltip text, to be displayed when a point is
#'   hovered over. Without it, hover text uses `text`, then resolved labels, and
#'   always retains the original row-number prefix. Explicit colors alone are
#'   not used as hover labels.
#' @param show_legend Show a categorical legend or numeric marker colorbar.
#' @return A Plotly widget.
#' @export
#' @examplesIf interactive()
#' # Embed with PCA
#' pca_iris <- stats::prcomp(iris[, -5], retx = TRUE, rank. = 2)
#'
#' # Load the plotly package
#' library("plotly")
#'
#' # Visualize the resulting embedding, colored by iris species, using the
#' # rainbow color scheme
#' embed_plotly(pca_iris$x, iris$Species,
#'   color_scheme = rainbow,
#'   title = "iris PCA"
#' )
#'
#' # topo.colors scheme
#' embed_plotly(pca_iris$x, iris$Species, color_scheme = topo.colors)
#'
#' # Pass in data frame and it will use the last (in this case, only) factor
#' # column it finds
#' embed_plotly(pca_iris$x, iris)
#'
#' # Don't have to see a legend if the tooltips will do
#' embed_plotly(pca_iris$x, iris, show_legend = FALSE)
#'
#' # Custom tooltips
#' embed_plotly(pca_iris$x, iris, tooltip = paste("Species:", iris$Species))
#'
#' # Use the "Dark2" RColorBrewer scheme
#' embed_plotly(pca_iris$x, iris, color_scheme = "RColorBrewer::Dark2")
#'
#' # Can plot the category names instead of points, but looks bad if they're
#' # long (or the dataset is large)
#' embed_plotly(pca_iris$x, iris$Species, cex = 0.5, text = iris$Species)
#'
#' # Visualize numeric value (petal length) as a color
#' embed_plotly(pca_iris$x, iris$Petal.Length, color_scheme = "RColorBrewer::Blues")
#'
#' # Can force axes to be equal size to stop cluster being distorted in one
#' # direction
#' embed_plotly(pca_iris$x, iris$Petal.Length,
#'   color_scheme = "RColorBrewer::Blues",
#'   equal_axes = TRUE
#' )
embed_plotly <- function(
  coords,
  x = NULL,
  colors = NULL,
  color_scheme = NULL,
  num_colors = 15,
  alpha_scale = 1,
  limits = NULL,
  clip_limit_values = TRUE,
  title = NULL,
  show_legend = TRUE,
  cex = 1,
  text = NULL,
  tooltip = NULL,
  equal_axes = FALSE,
  pc_axes = FALSE,
  xlim = NULL,
  ylim = NULL,
  rev = FALSE,
  verbose = FALSE,
  fixed_aspect = FALSE,
  overlays = NULL,
  show_axes = TRUE,
  NA_color = NULL
) {
  if (!requireNamespace("plotly", quietly = TRUE)) {
    stop(
      "Package \"plotly\" must be installed to use embed_plotly().",
      call. = FALSE
    )
  }

  validate_logical_scalar(show_axes, "'show_axes'")
  validate_logical_scalar(show_legend, "'show_legend'")
  validate_logical_scalar(equal_axes, "'equal_axes'")
  validate_logical_scalar(fixed_aspect, "'fixed_aspect'")
  validate_logical_scalar(pc_axes, "'pc_axes'")
  validate_cex(cex)
  coord_res <- prepare_coords(
    coords,
    pc_axes = pc_axes,
    xlim = xlim,
    ylim = ylim,
    equal_axes = equal_axes,
    fixed_aspect = fixed_aspect
  )
  coords <- coord_res$coords
  n <- nrow(coords)
  if (!is.null(text)) {
    text <- recycle_input(text, n, "'text'")
  }
  if (!is.null(tooltip)) {
    tooltip <- recycle_input(tooltip, n, "'tooltip'")
  }
  color_res <- resolve_colors(
    x = x,
    colors = colors,
    n = n,
    color_scheme = color_scheme,
    num_colors = num_colors,
    limits = limits,
    alpha_scale = alpha_scale,
    NA_color = NA_color,
    rev = rev,
    verbose = verbose,
    clip_limit_values = clip_limit_values,
    map_colors = !is.null(text)
  )

  incident <- is.list(overlays) &&
    !is.data.frame(overlays) &&
    "mode" %in% names(overlays)
  if (incident) {
    if (
      !identical(sort(names(overlays)), c("edges", "mode")) ||
        !identical(overlays$mode, "incident") ||
        !is.data.frame(overlays$edges)
    ) {
      stop(
        "Supply an edge table or list(edges = table, mode = \"incident\").",
        call. = FALSE
      )
    }
    overlays <- overlays$edges
  }
  overlay <- resolve_overlay(overlays, coords, color_res$keep, pc_axes)
  # Missing colors hide marks, without filtering the graph or its coordinate frame.
  discrete <- color_res$kind == "discrete"
  continuous <- color_res$kind == "continuous"
  values <- if (discrete) {
    factor(color_res$labels, levels = names(color_res$palette))
  } else if (continuous) {
    color_res$mapped_values
  } else {
    color_res$colors
  }
  rows <- which(!is.na(values))
  layout_show_legend <- discrete && show_legend && length(rows) > 0L
  # A separate trace can show missing values without adding a category
  # or putting a literal color on the numeric scale. Clipped-out rows stay hidden.
  replaced <- integer()
  if (!is.null(NA_color) && !is.na(NA_color)) {
    if (discrete) {
      replaced <- which(is.na(values))
    } else if (continuous) {
      replaced <- which(!is.finite(color_res$labels))
    }
  }

  marks <- function(rows, replacement = FALSE) {
    hover <- plotly_hover_text(
      n = length(rows),
      row_ids = rows,
      tooltip = tooltip[rows],
      text = text[rows],
      labels = color_res$labels[rows]
    )
    marker <- textfont <- NULL
    if (is.null(text)) {
      marker <- list(size = cex * 6, opacity = alpha_scale)
      if (replacement) {
        marker$color <- plotly_colors(NA_color)
      } else if (continuous) {
        # A single surviving numeric value must still serialize as an array.
        marker$color <- I(values[rows])
        marker$colorscale <- plotly_colorscale(color_res$palette)
        marker$showscale <- show_legend
        marker$cmin <- color_res$limits[1]
        marker$cmax <- color_res$limits[2]
        if (show_legend) {
          marker$colorbar <- list(title = "")
        }
      } else if (!discrete) {
        marker$color <- plotly_colors(values[rows])
      }
    } else {
      textfont <- list(size = 12 * cex)
      if (replacement) {
        textfont$color <- plotly_colors(NA_color)
      } else if (!discrete) {
        textfont$color <- plotly_colors(color_res$colors[rows])
      }
    }
    p <- plotly::plot_ly(
      x = coords[rows, 1],
      y = coords[rows, 2],
      type = "scatter",
      mode = if (is.null(text)) "markers" else "text",
      split = if (discrete && !replacement) values[rows] else NULL,
      text = if (is.null(text)) hover else text[rows],
      hovertext = hover,
      hoverinfo = "text",
      marker = marker,
      opacity = if (is.null(text)) NULL else alpha_scale,
      textfont = textfont
    )
    if (incident) {
      p$x$attrs[[1L]]$customdata <- rows
    }
    p
  }
  if (length(rows)) {
    p <- marks(rows)
  } else {
    p <- plotly::plot_ly(
      x = range(coords[, 1]),
      y = range(coords[, 2]),
      type = "scatter",
      mode = "none",
      hoverinfo = "skip"
    )
  }
  p <-
    plotly::layout(
      p,
      title = title,
      xaxis = list(
        title = "X",
        visible = show_axes,
        zeroline = FALSE,
        showline = TRUE,
        showgrid = FALSE,
        range = coord_res$xlim,
        scaleanchor = if (coord_res$fixed_aspect) "y" else NULL,
        scaleratio = if (coord_res$fixed_aspect) 1 else NULL
      ),
      yaxis = list(
        title = "Y",
        visible = show_axes,
        zeroline = FALSE,
        showline = TRUE,
        showgrid = FALSE,
        range = coord_res$ylim
      ),
      showlegend = layout_show_legend
    )
  if (!discrete && length(rows) == n && is.null(overlay)) {
    return(p)
  }
  p <- plotly::plotly_build(p)
  if (discrete) {
    # Split follows observed factor levels. Plotly rewrites newlines in
    # trace names, so two different groups can have the same display name.
    palette <- plotly_colors(color_res$palette)
    for (i in seq_along(palette)) {
      if (is.null(text)) {
        p$x$data[[i]]$marker$color <- palette[[i]]
      } else {
        p$x$data[[i]]$textfont$color <- palette[[i]]
      }
    }
  }
  if (length(replaced)) {
    missing_plot <- marks(replaced, replacement = TRUE)
    extra <- plotly::plotly_build(missing_plot)$x$data[[1L]]
    extra$showlegend <- FALSE
    p$x$data[[length(p$x$data) + 1L]] <- extra
  }
  if (length(rows) > 0L && length(rows) + length(replaced) < n) {
    p$x$data[[length(p$x$data) + 1L]] <- list(
      type = "scatter",
      mode = "none",
      hoverinfo = "skip",
      showlegend = FALSE,
      x = range(coords[, 1]),
      y = range(coords[, 2])
    )
  }
  if (is.null(overlay)) {
    return(p)
  }
  pairs <- overlay$pairs
  if (incident) {
    traces <- list(plotly_edge_trace(numeric(), numeric(), 0.7, width = 1.5))
    p <- add_incident_handler(p, pairs, coords)
  } else if (!is.null(overlay$paths)) {
    traces <- lapply(path_batches(overlay), function(batch) {
      plotly_edge_trace(batch$x, batch$y, batch$alpha)
    })
  } else {
    x <- as.vector(rbind(coords[pairs$from, 1], coords[pairs$to, 1], NA_real_))
    y <- as.vector(rbind(coords[pairs$from, 2], coords[pairs$to, 2], NA_real_))
    traces <- list(plotly_edge_trace(x, y, 0.25))
  }
  p$x$data <- c(traces, p$x$data)
  p
}

plotly_edge_trace <- function(x, y, alpha, width = 1) {
  alpha <- format(
    alpha,
    digits = 15L,
    decimal.mark = ".",
    scientific = FALSE,
    trim = TRUE
  )
  list(
    type = "scatter",
    mode = "lines",
    line = list(color = paste0("rgba(64,64,64,", alpha, ")"), width = width),
    x = x,
    y = y,
    connectgaps = FALSE,
    hoverinfo = "skip",
    showlegend = FALSE
  )
}

add_incident_handler <- function(p, pairs, coords) {
  # Offsets and neighbors use zero-based indexing in the browser. Index both
  # ends so each click reads only the neighborhood of the selected row.
  from <- c(pairs$from, pairs$to)
  to <- c(pairs$to, pairs$from)
  graph <- list(
    offsets = c(0L, cumsum(tabulate(from, nbins = nrow(coords)))),
    neighbors = to[order(from, method = "radix")] - 1L,
    x = unname(coords[, 1]),
    y = unname(coords[, 2])
  )
  handler <- system.file(
    "js",
    "incident-edges.js",
    package = "vizier",
    mustWork = TRUE
  )
  htmlwidgets::onRender(p, readLines(handler, warn = FALSE), data = graph)
}

# R and CSS disagree even on common names like green and purple. Preserve
# hex and CSS-only inputs while translating R names once per distinct color.
plotly_colors <- function(colors) {
  colors <- as.character(colors)
  convert <- !startsWith(colors, "#") & !is.na(colors)
  if (any(convert)) {
    keys <- unique(colors[convert])
    hex <- vapply(
      keys,
      function(key) {
        rgba <- tryCatch(
          grDevices::col2rgb(key, alpha = TRUE),
          error = function(e) NULL
        )
        if (is.null(rgba)) {
          return(key)
        }
        grDevices::rgb(
          rgba[1],
          rgba[2],
          rgba[3],
          alpha = if (rgba[4] < 255) rgba[4] else NULL,
          maxColorValue = 255
        )
      },
      character(1),
      USE.NAMES = FALSE
    )
    colors[convert] <- hex[match(colors[convert], keys)]
  }
  colors
}

plotly_colorscale <- function(colors) {
  colors <- plotly_colors(colors)
  if (length(colors) == 1) {
    colors <- rep(colors, 2)
  }
  stops <- seq(0, 1, length.out = length(colors))
  unname(Map(function(stop, color) list(stop, color), stops, colors))
}

plotly_hover_text <- function(
  n,
  row_ids = seq_len(n),
  tooltip = NULL,
  text = NULL,
  labels = NULL
) {
  if (!is.null(tooltip)) {
    hover <- tooltip
  } else if (!is.null(text)) {
    hover <- text
  } else if (!is.null(labels)) {
    hover <- labels
  } else {
    hover <- rep("", n)
  }

  paste0(as.character(row_ids), ": ", hover)
}
