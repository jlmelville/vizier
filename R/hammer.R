#' Prepare Hammer Paths for Reuse Across Embedding Plots
#'
#' Bundle a graph once with Hammer edge bundling. Pass the result to the
#' `overlays` argument of [embed_plot()], [embed_ggplot()] or
#' [embed_plotly()]. Use `restyle_overlay()` to change opacity without
#' recomputing paths. Omitted options keep their previous values.
#'
#' @inheritParams embed_plot
#' @param edges An edge table as in [embed_edges()]. Self-loops are omitted.
#'   Each undirected pair keeps its first row and weight.
#' @param ... Must be empty. Name all following arguments in full.
#' @param alpha Use `"constant"` for opacity 0.25 or `"weight"` to map the
#'   numeric `weight` column linearly to opacity.
#' @param alpha_limits Increasing weight limits. Values outside these limits
#'   use the nearest endpoint.
#' @param alpha_range Opacities at the lower and upper weight limits.
#' @param alpha_bins Number of equally spaced opacity levels, at least two.
#'   Weights round to the nearest level, including both endpoints, with ties
#'   rounded up. Set to `NULL` to restore continuous opacity.
#' @param quality Use `"auto"` to allow grouping on large graphs or `"full"`
#'   to route each edge individually for all 12 rounds.
#' @param n_threads Maximum number of routing threads. Both 0 and 1 run
#'   serially. Thread count does not affect the resulting paths.
#' @param overlay A prepared overlay returned by `prepare_overlay()`.
#' @return A list of class `vizier_overlay` with the normalized `edges`,
#'   ordered `paths` (columns `x`, `y` and `edge_id`), resolved coordinates,
#'   axis setting and opacity settings. The `edge_id` in both tables
#'   identifies the original input edge row.
#' @details The native router samples each edge at 50 points and moves
#'   them toward shared density ridges over 12 iterations. A single retained
#'   edge stays straight. Coincident endpoints give a constant path. To limit
#'   detours, the finished curve is scaled toward its straight line until
#'   each sample lies within one quarter of the endpoint distance of its
#'   corresponding straight-line sample. The surrounding graph can still
#'   change the bend. Use straight edges to inspect individual connections.
#'
#'   Membership weights affect opacity. Drawing the result reuses the stored paths.
#'   Use the same coordinate rows and `pc_axes` setting in each plot.
#'   A display filter such as `top` hides whole paths.
#'   To route a different graph, subset the edges before preparing.
#'
#'   With automatic quality, graphs with fewer than 20,000 edges after
#'   self-loop and duplicate removal use full routing. At or above that cutoff,
#'   Hammer bins endpoint positions into 256 cells per axis. Edges joining
#'   the same unordered pair of cells share a representative if the graph
#'   averages at least three edges per representative. Otherwise Hammer uses
#'   full routing. Each representative contributes its edge count to the
#'   density for the first eight rounds. Each original edge then inherits
#'   its representative's bend and gets four rounds of individual refinement.
#'   Grouping preserves the endpoints and can change the curve between them.
#'
#'   Plotly uses one line trace per distinct displayed opacity. Set
#'   `alpha_bins = 4L` with `restyle_overlay()` to limit that widget to four edge traces.
#'   All 50 samples per edge still go to the browser.
#' @export
#' @examples
#' xy <- as.matrix(iris[1:8, c("Sepal.Length", "Sepal.Width")])
#' edges <- data.frame(from = 1:4, to = 5:8, weight = c(0.1, 0.4, 0.6, 1))
#' hammer <- prepare_overlay(xy, edges, alpha = "weight")
#' embed_plot(xy, colors = "navy", overlays = hammer)
#' binned <- restyle_overlay(hammer, alpha_bins = 4L)
#' if (requireNamespace("plotly", quietly = TRUE)) {
#'   embed_plotly(xy, colors = "navy", overlays = binned)
#' }
prepare_overlay <- function(
  coords,
  edges,
  ...,
  alpha = "constant",
  alpha_limits = c(0, 1),
  alpha_range = c(0.01, 0.25),
  alpha_bins = NULL,
  quality = "auto",
  n_threads = 0L,
  pc_axes = FALSE
) {
  if (missing(edges) || !is.data.frame(edges)) {
    stop(
      'Supply an edge table directly, e.g. prepare_overlay(xy, edges, alpha = "weight").',
      call. = FALSE
    )
  }
  if (...length()) {
    stop(
      "Name each option in full, e.g. alpha_bins = 4L. See ?prepare_overlay.",
      call. = FALSE
    )
  }
  validate_logical_scalar(pc_axes, "'pc_axes'")
  coords <- prepare_coords(coords, pc_axes = pc_axes)$coords
  if (
    !is.character(quality) ||
      length(quality) != 1L ||
      !is.null(dim(quality)) ||
      !quality %in% c("auto", "full")
  ) {
    stop("'quality' must be \"auto\" or \"full\".", call. = FALSE)
  }
  input <- edges
  edges <- overlay_pairs(input, nrow(coords), rep(TRUE, nrow(coords)))
  weight <- input[["weight"]]
  if (!is.null(weight)) {
    if (!is.null(dim(weight))) {
      stop("The weight column must be a vector.", call. = FALSE)
    }
    edges$weight <- weight[edges$edge_id]
  }
  overlay <- structure(
    list(
      coords = coords,
      pc_axes = pc_axes,
      edges = edges,
      quality = quality,
      n_threads = n_threads,
      alpha = alpha,
      alpha_limits = alpha_limits,
      alpha_range = alpha_range,
      alpha_bins = alpha_bins
    ),
    class = "vizier_overlay"
  )
  overlay_alpha(overlay, validate_only = TRUE)
  if (
    !is.numeric(n_threads) ||
      length(n_threads) != 1L ||
      !is.null(dim(n_threads)) ||
      !is.finite(n_threads) ||
      n_threads < 0 ||
      n_threads > .Machine$integer.max ||
      n_threads != floor(n_threads)
  ) {
    stop("'n_threads' must be a nonnegative integer.", call. = FALSE)
  }
  overlay$paths <- hammer_paths(
    coords,
    edges$from,
    edges$to,
    edges$edge_id,
    as.integer(n_threads),
    quality == "auto"
  )
  overlay
}

#' @rdname prepare_overlay
#' @export
restyle_overlay <- function(
  overlay,
  ...,
  alpha,
  alpha_limits,
  alpha_range,
  alpha_bins
) {
  if (...length()) {
    stop(
      "Name each opacity option in full, e.g. alpha_bins = 4L. See ?restyle_overlay.",
      call. = FALSE
    )
  }
  overlay <- checked_overlay(overlay)
  if (!missing(alpha)) {
    overlay["alpha"] <- list(alpha)
  }
  if (!missing(alpha_limits)) {
    overlay["alpha_limits"] <- list(alpha_limits)
  }
  if (!missing(alpha_range)) {
    overlay["alpha_range"] <- list(alpha_range)
  }
  if (!missing(alpha_bins)) {
    overlay["alpha_bins"] <- list(alpha_bins)
  }
  overlay_alpha(overlay, validate_only = TRUE)
  overlay
}

checked_overlay <- function(overlay) {
  if (!inherits(overlay, "vizier_overlay")) {
    stop("Supply the result of prepare_overlay().", call. = FALSE)
  }
  # Earlier prepared objects stored only explicitly supplied opacity options.
  if ("route" %in% names(overlay)) {
    overlay$route <- NULL
    if (is.null(overlay[["alpha"]])) {
      overlay$alpha <- "constant"
    }
    if (is.null(overlay[["alpha_limits"]])) {
      overlay$alpha_limits <- c(0, 1)
    }
    if (is.null(overlay[["alpha_range"]])) {
      overlay$alpha_range <- c(0.01, 0.25)
    }
  }
  fields <- c(names(formals(prepare_overlay)), "paths")
  unknown <- setdiff(names(overlay), fields)
  if (length(unknown)) {
    stop(
      "Unknown field '",
      unknown[1L],
      "'. Use restyle_overlay() to change opacity.",
      call. = FALSE
    )
  }
  overlay
}

#' @export
print.vizier_overlay <- function(x, ...) {
  overlay <- checked_overlay(x)
  cat("Hammer overlay\nRetained edges:", nrow(overlay$edges), "\n")
  cat("Quality:", overlay$quality, "\n")
  if (identical(overlay$alpha, "weight")) {
    bins <- overlay[["alpha_bins"]]
    cat(
      "Opacity by weight:",
      paste(overlay$alpha_limits, collapse = " to "),
      "maps to",
      paste(overlay$alpha_range, collapse = " to "),
      if (is.null(bins)) "(continuous)" else paste0("(", bins, " levels)"),
      "\n"
    )
  } else {
    cat("Opacity: constant (0.25)\n")
  }
  invisible(x)
}

overlay_alpha <- function(overlay, validate_only = FALSE) {
  edges <- overlay$edges
  alpha <- overlay[["alpha"]]
  if (!identical(alpha, "constant") && !identical(alpha, "weight")) {
    stop('Use alpha = "constant" or alpha = "weight".', call. = FALSE)
  }
  if (
    alpha == "weight" &&
      (!is.numeric(edges[["weight"]]) ||
        !is.null(dim(edges$weight)) ||
        any(!is.finite(edges$weight)))
  ) {
    stop(
      'Use alpha = "weight" with a finite numeric weight column.',
      call. = FALSE
    )
  }
  limits <- overlay[["alpha_limits"]]
  range <- overlay[["alpha_range"]]
  if (
    !is.numeric(limits) ||
      !is.null(dim(limits)) ||
      length(limits) != 2L ||
      any(!is.finite(limits)) ||
      limits[1] >= limits[2]
  ) {
    stop("'alpha_limits' must be two increasing finite numbers.", call. = FALSE)
  }
  if (
    !is.numeric(range) ||
      !is.null(dim(range)) ||
      length(range) != 2L ||
      any(!is.finite(range)) ||
      range[1] > range[2] ||
      any(range < 0 | range > 1)
  ) {
    stop(
      "'alpha_range' must be two ordered opacities in [0, 1].",
      call. = FALSE
    )
  }
  bins <- overlay[["alpha_bins"]]
  if (
    !is.null(bins) &&
      (!is.numeric(bins) ||
        !is.null(dim(bins)) ||
        length(bins) != 1L ||
        !is.finite(bins) ||
        bins < 2 ||
        bins != trunc(bins))
  ) {
    stop("'alpha_bins' must be an integer of at least two.", call. = FALSE)
  }
  if (validate_only) {
    return(invisible(NULL))
  }
  if (alpha == "constant") {
    return(rep(0.25, nrow(edges)))
  }
  t <- pmin(1, pmax(0, (edges$weight - limits[1]) / diff(limits)))
  if (!is.null(bins)) {
    t <- floor(t * (bins - 1) + 0.5) / (bins - 1)
  }
  range[1] + t * diff(range)
}

resolve_overlay <- function(overlays, coords, keep, pc_axes) {
  if (inherits(overlays, "vizier_overlay")) {
    overlays <- checked_overlay(overlays)
    if (
      !identical(pc_axes, overlays$pc_axes) ||
        !identical(dim(coords), dim(overlays$coords)) ||
        !all(coords == overlays$coords)
    ) {
      stop(
        "Use the coordinates and pc_axes setting used to prepare the overlay.",
        call. = FALSE
      )
    }
  } else if (is.list(overlays) && !is.data.frame(overlays)) {
    if ("mode" %in% names(overlays)) {
      stop(
        'Use embed_plotly(xy, overlays = edges, overlay_mode = "incident").',
        call. = FALSE
      )
    }
    stop(
      "Pass an edge table or use overlays = prepare_overlay(xy, edges).",
      call. = FALSE
    )
  } else {
    pairs <- overlay_pairs(overlays, nrow(coords), keep)
    if (NROW(pairs)) {
      return(list(pairs = pairs))
    }
    return(NULL)
  }
  edges <- overlays$edges
  alpha <- overlay_alpha(overlays)
  visible <- keep[edges$from] & keep[edges$to]
  if (!any(visible)) {
    return(NULL)
  }

  # Preparation writes one fixed-size block per retained edge, in table
  # order. Original IDs may have gaps after removing loops and duplicates.
  paths <- overlays$paths
  samples <- nrow(paths) %/% nrow(edges)
  if (!all(visible)) {
    paths <- paths[rep(visible, each = samples), , drop = FALSE]
    alpha <- alpha[visible]
  }
  list(paths = paths, alpha = alpha, samples = samples)
}

# Group edges before expanding to vertices. Keep first-occurrence stroke
# order and insert a single NA between paths in each stroke.
path_batches <- function(overlay) {
  paths <- overlay$paths
  alpha <- overlay$alpha
  samples <- overlay$samples
  groups <- split(seq_along(alpha), match(alpha, unique(alpha)))
  offsets <- c(seq_len(samples), NA_integer_)
  lapply(unname(groups), function(edges) {
    starts <- (edges - 1L) * samples
    if (length(edges) == 1L) {
      rows <- starts + seq_len(samples)
    } else {
      rows <- rep(starts, each = samples + 1L) + offsets
      length(rows) <- length(rows) - 1L
    }
    list(x = paths$x[rows], y = paths$y[rows], alpha = alpha[edges[1L]])
  })
}
