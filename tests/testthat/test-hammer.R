hammer_fixture <- function() {
  list(
    xy = cbind(c(1, 4, 0, 3, 7, 5, 2), c(2, 0, 4, 5, 1, 3, 8)),
    edges = data.frame(
      from = c(3, 2, 5, 4, 2, 1, 1),
      to = c(3, 6, 3, 1, 1, 4, 5),
      weight = c(1, 0.02, 0.26, 0.52, 0.73, 0.1, 0.95)
    )
  )
}

test_that("one Hammer preparation supplies all three renderers", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("plotly")
  fixture <- hammer_fixture()
  xy <- fixture$xy
  edges <- fixture$edges
  original <- vizier:::hammer_paths
  calls <- 0L
  local_mocked_bindings(
    hammer_paths = function(...) {
      calls <<- calls + 1L
      original(...)
    },
    .package = "vizier"
  )
  hammer <- prepare_overlay(xy, edges, alpha = "weight", pc_axes = TRUE)
  ids <- c(2L, 3L, 4L, 5L, 7L)
  expect_identical(hammer$edges$edge_id, ids)
  expect_equal(hammer$edges$weight, edges$weight[ids])
  alpha <- 0.01 + 0.24 * edges$weight[ids]
  rotated <- vizier:::pc_rotate(xy)
  paths <- lapply(ids, function(id) {
    path <- hammer$paths[hammer$paths$edge_id == id, c("x", "y")]
    endpoints <- unname(as.matrix(path[c(1L, nrow(path)), ]))
    rows <- c(edges$from[id], edges$to[id])
    forward <- rotated[rows, , drop = FALSE]
    expect_true(
      min(max(abs(endpoints - forward)), max(abs(endpoints - forward[2:1, ]))) <
        1e-8
    )
    path
  })

  strokes <- list()
  local_mocked_bindings(
    lines = function(x, y, col) {
      strokes[[length(strokes) + 1L]] <<- list(x = x, y = y, col = col)
    },
    .package = "graphics"
  )
  score <- seq_len(nrow(xy))
  base_plot_args(xy, score, overlays = hammer, pc_axes = TRUE)
  expect_length(strokes, length(ids))
  for (i in seq_along(paths)) {
    expect_equal(strokes[[i]]$x, paths[[i]]$x)
    expect_equal(strokes[[i]]$y, paths[[i]]$y)
    expect_equal(
      unname(grDevices::col2rgb(strokes[[i]]$col, alpha = TRUE)[4]),
      round(255 * alpha[i])
    )
  }
  p <- embed_ggplot(xy, score, overlays = hammer, pc_axes = TRUE)
  layer <- ggplot2::ggplot_build(p)$data[[1]]
  expect_equal(layer$x, hammer$paths$x)
  expect_equal(layer$y, hammer$paths$y)
  expect_equal(as.numeric(layer$alpha), alpha[match(hammer$paths$edge_id, ids)])

  binned <- restyle_overlay(hammer, alpha_bins = 4L)
  expect_identical(restyle_overlay(binned, alpha_bins = NULL), hammer)
  widget <- embed_plotly(xy, score, overlays = binned, pc_axes = TRUE)
  traces <- plotly::plotly_build(widget)$x$data
  points <- plotly::plotly_build(embed_plotly(xy, score, pc_axes = TRUE))
  expect_identical(traces[-(1:4)], points$x$data)
  colors <- vapply(traces[1:4], function(trace) trace$line$color, "")
  levels <- c(0.01, 0.09, 0.17, 0.25)
  bin <- c(1L, 2L, 3L, 3L, 4L)
  for (i in seq_along(levels)) {
    trace <- traces[[match(paste0("rgba(64,64,64,", levels[i], ")"), colors)]]
    expect_identical(trace$mode, "lines")
    expect_identical(trace$hoverinfo, "skip")
    expect_false(trace$showlegend)
    expect_false(trace$connectgaps)
    for (axis in c("x", "y")) {
      expected <- unlist(
        lapply(paths[bin == i], function(path) {
          c(path[[axis]], NA_real_)
        }),
        use.names = FALSE
      )
      expect_equal(as.numeric(trace[[axis]]), head(expected, -1L))
    }
  }
  expect_identical(binned$paths, hammer$paths)
  expect_null(hammer$alpha_bins)
  expect_identical(calls, 1L)
})

test_that("display filtering and coordinate checks agree", {
  skip_if_not_installed("ggplot2")
  fixture <- hammer_fixture()
  xy <- fixture$xy
  hammer <- prepare_overlay(xy, fixture$edges, quality = "full")
  # Rows one and four have the two highest scores.
  scores <- c(7, 1, 2, 6, 3, 4, 5)
  p <- embed_ggplot(xy, scores, top = 2, overlays = hammer)
  expect_equal(
    p$layers[[1]]$data$edge_id,
    hammer$paths$edge_id[hammer$paths$edge_id == 4L]
  )
  coords <- as.data.frame(xy)
  p <- embed_ggplot(coords, scores, top = 2, overlays = hammer)
  expect_equal(p$layers[[1]]$data$x, hammer$paths$x[hammer$paths$edge_id == 4L])
  expect_error(embed_ggplot(xy[-1, ], overlays = hammer), "coordinates")
  expect_error(embed_ggplot(xy[7:1, ], overlays = hammer), "coordinates")
  expect_error(embed_ggplot(xy, overlays = hammer, pc_axes = TRUE), "pc_axes")
  expect_length(embed_ggplot(xy, scores, top = 1, overlays = hammer)$layers, 1L)
})

test_that("preparation and restyling reject obsolete or inexact options", {
  f <- hammer_fixture()
  xy <- f$xy
  edges <- f$edges
  old <- list(edges = edges, route = "hammer")
  expect_error(prepare_overlay(xy, old), "prepare_overlay")
  expect_error(prepare_overlay(xy, overlay = old), "prepare_overlay")
  expect_error(base_plot_args(xy, overlays = old), "prepare_overlay")
  expect_error(prepare_overlay(xy, edges, alpha_bin = 4), "alpha_bins")
  expect_error(prepare_overlay(xy, edges, "weight"), "full")
  expect_error(prepare_overlay(xy, edges, n_threads = matrix(1)), "n_threads")
  h <- prepare_overlay(xy, edges)
  expect_error(restyle_overlay(old), "prepare_overlay")
  expect_error(restyle_overlay(h, alpha_bin = 3), "alpha_bins")
  expect_error(restyle_overlay(h, quality = "full"), "opacity")
  for (bad in list("w", NULL, matrix("weight"), c("constant", "weight"))) {
    expect_error(prepare_overlay(xy, edges, alpha = bad), "alpha")
    expect_error(restyle_overlay(h, alpha = bad), "alpha")
  }
  expect_error(restyle_overlay(h, alpha_limits = matrix(0:1)), "alpha_limits")
  expect_error(restyle_overlay(h, alpha_range = matrix(0:1)), "alpha_range")
  expect_error(restyle_overlay(h, alpha_bins = matrix(2)), "alpha_bins")
  h$alpha_bin <- 4
  expect_error(base_plot_args(xy, overlays = h), "alpha_bin.*restyle_overlay")
})

test_that("empty graphs and saved preparations have usable defaults", {
  xy <- hammer_fixture()$xy
  empty <- data.frame(from = integer(), to = integer())
  h <- prepare_overlay(xy, empty)
  expect_equal(nrow(h$paths), 0L)
  expect_error(prepare_overlay(xy, empty, alpha_bins = 1), "alpha_bins")
  expect_error(prepare_overlay(xy, empty, alpha = "weight"), "weight")
  expect_output(printed <- withVisible(print(h)), "edges: 0.*auto.*constant")
  expect_false(printed$visible)
  expect_identical(printed$value, h)
  empty$weight <- numeric()
  weighted <- prepare_overlay(xy, empty, alpha = "weight", quality = "full")
  expect_output(print(weighted), "full.*weight.*continuous")
  h <- prepare_overlay(xy, hammer_fixture()$edges)
  # Version 0.7.0 saved the route but did not record a quality setting.
  old <- h[c("coords", "pc_axes", "edges", "paths")]
  old$route <- "hammer"
  class(old) <- "vizier_overlay"
  expect_output(print(old), "Quality: not recorded")
  local_mocked_bindings(lines = function(...) NULL, .package = "graphics")
  expect_silent(base_plot_args(xy, overlays = old))
  binned <- restyle_overlay(old, alpha = "weight", alpha_bins = 3L)
  expect_output(print(binned), "edges: 5.*Quality: not recorded.*3 levels")
  expect_identical(binned$paths, h$paths)
})

test_that("weight mapping validates, clips and rounds at draw time", {
  f <- hammer_fixture()
  style <- prepare_overlay(f$xy, f$edges, alpha = "weight")
  style$edges$weight <- c(-1, 0, 0.55, 1, 2)
  expect_equal(vizier:::overlay_alpha(style), c(0.01, 0.01, 0.142, 0.25, 0.25))
  style <- restyle_overlay(
    style,
    alpha_limits = c(0, 2),
    alpha_range = c(0.2, 0.8),
    alpha_bins = 3L
  )
  expect_equal(vizier:::overlay_alpha(style), c(0.2, 0.2, 0.5, 0.5, 0.8))
  expect_error(restyle_overlay(style, alpha_bins = 1.5), "alpha_bins")
  expect_error(restyle_overlay(style, alpha_range = c(0, 2)), "alpha_range")
  expect_error(restyle_overlay(style, alpha_limits = c(1, 1)), "alpha_limits")
})

test_that("native Hammer paths match the reference at every thread count", {
  fixture <- hammer_fixture()
  route <- function(threads) {
    prepare_overlay(fixture$xy, fixture$edges, n_threads = threads)$paths
  }
  serial <- route(0L)
  expect_identical(route(1L), serial)
  expect_identical(route(3L), serial)
  expect_equal(nrow(serial), 250L)
  # Vertex 25 in each path, from edgebundle 1.0.1 with its default settings.
  mid <- seq(25L, nrow(serial), by = 50L)
  expect_equal(
    serial$x[mid],
    c(4.27667640, 3.14069397, 1.93087738, 2.56869634, 3.87557543),
    tolerance = 1e-7
  )
  expect_equal(
    serial$y[mid],
    c(1.36540118, 1.98670796, 3.45156685, 1.12329877, 1.15846022),
    tolerance = 1e-7
  )
  for (bad in list(-1, 1.5, NA_real_, Inf, "4", c(1, 2), 2^31)) {
    expect_error(route(bad), "n_threads")
  }
})

test_that("Hammer quality accepts only auto and full", {
  fixture <- hammer_fixture()
  for (bad in list(
    "a",
    "grouped",
    NA_character_,
    TRUE,
    c("auto", "full"),
    character(),
    matrix("auto")
  )) {
    expect_error(
      prepare_overlay(fixture$xy, fixture$edges, quality = bad),
      "'quality'"
    )
  }
})

test_that("automatic grouping uses the number of distinct routed edges", {
  i <- seq_len(201L)
  xy <- cbind(10 * (i %% 5) + 0.01 * cos(i), 5 * (i %% 3) + 0.01 * sin(i))
  xy[16L, ] <- xy[1L, ]
  pairs <- utils::combn(i, 2L)[, seq_len(20000L)]
  edges <- data.frame(from = pairs[1L, ], to = pairs[2L, ])
  # Duplicates and loops increase the raw count past the cutoff.
  small <- rbind(edges[-20000L, ], c(2L, 1L), c(1L, 1L))
  route <- function(edges, quality = "auto", threads = 1L) {
    prepare_overlay(xy, edges, quality = quality, n_threads = threads)
  }
  expect_identical(route(small)$paths, route(small, "full")$paths)
  auto <- route(edges)
  expect_identical(auto$quality, "auto")
  expect_identical(auto$paths, route(edges, "auto", 3L)$paths)
  full <- route(edges, "full")
  expect_identical(auto$edges, full$edges)
  coincident <- which(edges$from == 1L & edges$to == 16L)
  for (h in list(auto, full)) {
    path <- h$paths[h$paths$edge_id == coincident, ]
    expect_identical(path$x, rep(xy[1, 1], 50))
    expect_identical(path$y, rep(xy[1, 2], 50))
  }
  expect_false(identical(auto$paths$x, full$paths$x))
  expect_identical(auto$paths$edge_id, rep(seq_len(nrow(edges)), each = 50L))
  starts <- seq.int(1L, nrow(auto$paths), by = 50L)
  for (axis in seq_len(2L)) {
    column <- auto$paths[[c("x", "y")[axis]]]
    expect_true(all(is.finite(column)))
    expect_equal(column[starts], xy[edges$from, axis])
    expect_equal(column[starts + 49L], xy[edges$to, axis])
  }
})

test_that("auto falls back to full for large graphs with dispersed edges", {
  i <- seq_len(201L)
  xy <- cbind(cos(i), sin(2 * i))
  pairs <- utils::combn(i, 2L)
  edges <- data.frame(from = pairs[1L, ], to = pairs[2L, ])
  serial <- prepare_overlay(xy, edges, n_threads = 1L)
  expect_identical(
    serial$paths,
    prepare_overlay(xy, edges, quality = "full")$paths
  )
  expect_identical(
    prepare_overlay(xy, edges, n_threads = 3L)$paths,
    serial$paths
  )
  starts <- seq.int(1L, nrow(serial$paths), by = 50L)
  ends <- starts + 49L
  for (axis in seq_len(2L)) {
    column <- serial$paths[[c("x", "y")[axis]]]
    expect_true(all(is.finite(column)))
    expect_equal(column[starts], xy[serial$edges$from, axis])
    expect_equal(column[ends], xy[serial$edges$to, axis])
  }
})

test_that("Hammer routes a graph with coincident integer coordinates", {
  xy <- matrix(7L, nrow = 3L, ncol = 2L)
  edges <- data.frame(from = 3L, to = 1L)
  paths <- prepare_overlay(xy, edges, n_threads = 4L)$paths
  expect_identical(paths$x, rep(7, 50))
  expect_identical(paths$y, rep(7, 50))
  expect_identical(paths$edge_id, rep(1L, 50))
})

test_that("one retained edge is straight after removing loops and duplicates", {
  edges <- data.frame(
    from = c(1, 2, 1),
    to = c(1, 1, 2),
    weight = c(0, .75, .25)
  )
  for (y in c(0, 2)) {
    h <- prepare_overlay(cbind(0:1, c(0, y)), edges)
    expect_identical(h$paths$edge_id, rep(2L, 50))
    expect_equal(h$edges$weight, .75)
    expect_equal(h$paths$x, seq(0, 1, length.out = 50))
    expect_equal(h$paths$y, seq(0, y, length.out = 50))
  }
})

test_that("Hammer bounds short detours without flattening parallel bridges", {
  xy <- rbind(
    cbind(rep(0:1, each = 11), rep(seq(-.05, .05, by = .01), 2)),
    c(0, .00001)
  )
  edges <- data.frame(from = 1:12, to = c(12:22, 23))
  edges$from[12] <- 6L
  h <- prepare_overlay(xy, edges)
  expect_identical(prepare_overlay(xy, edges, n_threads = 3L)$paths, h$paths)
  # The bridges start 0.1 units apart and converge near their midpoints.
  y <- matrix(h$paths$y, 50L)
  expect_lt(diff(range(y[25, 1:11])), .02)
  short <- h$paths[h$paths$edge_id == 12, ]
  expect_equal(short$y[c(1, 50)], c(0, .00001))
  displacement <- sqrt(
    short$x^2 + (short$y - seq(0, .00001, length.out = 50))^2
  )
  expect_lte(max(displacement), .00001 * .25 + 1e-14)
})

test_that("retained edge blocks preserve gaps, stroke order and editable weights", {
  f <- hammer_fixture()
  h <- prepare_overlay(f$xy, f$edges, alpha = "weight")
  h$edges$weight <- c(1, 0, 1, 0, 1)
  strokes <- list()
  local_mocked_bindings(
    lines = function(x, y, col) {
      strokes[[length(strokes) + 1L]] <<- list(x = x, y = y, col = col)
    },
    .package = "graphics"
  )
  base_plot_args(f$xy, 1:7, top = 6, overlays = h)
  # Dropping row one retains IDs 2 and 3, belonging to different bins.
  expect_length(strokes, 2L)
  for (i in 1:2) {
    expect_equal(strokes[[i]]$x, h$paths$x[h$paths$edge_id == i + 1L])
  }
  strokes <- list()
  base_plot_args(f$xy, overlays = h)
  expect_length(strokes, 2L)
  expect_equal(which(is.na(strokes[[1]]$x)), c(51L, 102L))
  expect_equal(
    strokes[[1]]$y[!is.na(strokes[[1]]$y)],
    h$paths$y[h$paths$edge_id %in% c(2L, 4L, 7L)]
  )
  expect_equal(strokes[[1]]$col, "#40404040")
  expect_equal(strokes[[2]]$col, "#40404003")
  f$edges$weight <- I(matrix(1, 7, 2))
  expect_error(prepare_overlay(f$xy, f$edges, alpha = "weight"), "weight")
})
