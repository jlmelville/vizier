test_that("Plotly batches straight edges and preserves the built point traces", {
  skip_if_not_installed("plotly")
  xy <- cbind(c(0, 4, 2, 7), c(1, 2, 0, 4))
  edges <- data.frame(from = c(1, 2, 3), to = c(2, 1, 4))
  cases <- list(
    list(colors = "grey"),
    list(x = 1:4, limits = c(0, 5)),
    list(
      x = factor(c("b", "a", "b", "a")),
      color_scheme = c(a = "blue", b = "red")
    )
  )
  for (case in cases) {
    for (labels in list(NULL, letters[1:4])) {
      args <- c(list(coords = xy, text = labels, tooltip = letters[1:4]), case)
      original <- plotly::plotly_build(do.call(embed_plotly, args))
      widget <- do.call(embed_plotly, c(args, list(overlays = edges)))
      result <- plotly::plotly_build(widget)
      line <- result$x$data[[1]]
      expect_identical(result$x$data[-1], original$x$data)
      expect_identical(result$x$layout$showlegend, original$x$layout$showlegend)
      expect_identical(line$mode, "lines")
      expect_identical(line$hoverinfo, "skip")
      expect_false(line$showlegend)
      expect_false(line$connectgaps)
      expect_equal(as.numeric(line$x), c(0, 4, NA, 2, 7, NA))
      expect_equal(as.numeric(line$y), c(1, 2, NA, 0, 4, NA))
    }
  }
  expect_true(grepl(
    '"x":[0,4,null,2,7,null]',
    plotly::plotly_json(widget, pretty = FALSE),
    fixed = TRUE
  ))
})

test_that("incident mode indexes both ends and preserves original row IDs", {
  skip_if_not_installed("plotly")
  xy <- cbind(1:6, c(0, 3, 1, 4, 2, 5))
  pairs <- data.frame(from = c(1, 2, 4, 5, 3), to = c(2, 1, 2, 2, 4))
  group <- factor(c("b", "a", "b", "a", "b", "c"))
  rotated <- vizier:::pc_rotate(xy)

  for (label in list(NULL, letters[1:6])) {
    p <- embed_plotly(
      xy,
      group,
      overlays = pairs,
      overlay_mode = "incident",
      text = label,
      pc_axes = TRUE
    )
    traces <- plotly::plotly_build(p)$x$data
    expect_length(traces, 4L)
    expect_length(traces[[1]]$x, 0L)
    expect_identical(traces[[1]]$hoverinfo, "skip")
    expect_false(traces[[1]]$showlegend)
    expect_equal(
      lapply(traces[-1], function(t) as.integer(t$customdata)),
      list(c(2L, 4L), c(1L, 3L, 5L), 6L)
    )
    graph <- p$jsHooks$render[[1]]$data
    expect_equal(graph$x, rotated[, 1])
    expect_equal(graph$y, rotated[, 2])
    expect_equal(diff(graph$offsets), c(1, 3, 1, 2, 1, 0))
    positions <- seq.int(graph$offsets[2] + 1L, graph$offsets[3])
    expect_equal(sort(graph$neighbors[positions] + 1L), c(1, 4, 5))
  }
})

test_that("the browser callback replaces or clears the same line trace", {
  node <- Sys.which("node")
  skip_if(
    !nzchar(node),
    "Node.js is required to exercise the JavaScript callback."
  )
  handler <- system.file(
    "js",
    "incident-edges.js",
    package = "vizier",
    mustWork = TRUE
  )
  script <- testthat::test_path("incident-click.js")
  expect_equal(system2(node, shQuote(c(script, handler))), 0L)
})

test_that("incident mode validates its table and handles an empty graph", {
  skip_if_not_installed("plotly")
  xy <- cbind(1:3, 3:1)
  e <- data.frame(from = integer(), to = integer())
  p <- embed_plotly(xy, colors = "red", overlays = e, overlay_mode = "incident")
  expect_length(plotly::plotly_build(p)$x$data, 1L)
  expect_error(
    embed_plotly(xy, overlays = list(edges = e, mode = "incident")),
    "overlay_mode"
  )
  for (mode in list("i", c("all", "incident"), matrix("all"), NULL)) {
    expect_error(
      embed_plotly(xy, overlays = e, overlay_mode = mode),
      "overlay_mode"
    )
  }
  expect_error(embed_plotly(xy, overlay_mode = "incident"), "edge table")
  h <- prepare_overlay(xy, e)
  expect_error(
    embed_plotly(xy, overlays = h, overlay_mode = "incident"),
    "edge table"
  )
  bad <- data.frame(from = 1L, to = 4L)
  expect_error(
    embed_plotly(xy, overlays = bad, overlay_mode = "incident"),
    "row IDs"
  )
})

test_that("embed_plotly accepts paletteer color vectors", {
  testthat::skip_if_not_installed("plotly")

  pca_iris <- stats::prcomp(iris[, -5], retx = TRUE, rank. = 2)

  p <- embed_plotly(
    pca_iris$x,
    iris,
    color_scheme = "jcolors::rainbow::c",
    cex = 2,
    title = "jcolors rainbow (continuous)"
  )

  expect_s3_class(p, "plotly")
  expect_s3_class(plotly::plotly_build(p), "plotly")
})

test_that("embed_plotly builds representative plotly widgets", {
  testthat::skip_if_not_installed("plotly")

  pca_iris <- stats::prcomp(iris[, -5], retx = TRUE, rank. = 2)
  idx <- c(1:5, 51:55, 101:105)
  coords <- pca_iris$x[idx, ]
  species <- droplevels(iris$Species[idx])

  cases <- list(
    factor = embed_plotly(
      coords,
      species,
      color_scheme = c("#AA0000", "#0055AA", "#118833")
    ),
    character = embed_plotly(
      coords,
      as.character(species),
      color_scheme = c("#AA0000", "#0055AA", "#118833")
    ),
    numeric = embed_plotly(
      coords,
      iris$Petal.Length[idx],
      color_scheme = "RColorBrewer::Blues"
    ),
    numeric_limits = embed_plotly(
      coords,
      iris$Petal.Length[idx],
      color_scheme = "RColorBrewer::Blues",
      limits = c(2, 5)
    ),
    explicit_colors = embed_plotly(
      coords,
      colors = rep(c("#AA0000", "#0055AA", "#118833"), length.out = length(idx))
    ),
    text_labels = embed_plotly(
      coords,
      species,
      color_scheme = c("#AA0000", "#0055AA", "#118833"),
      text = as.character(species)
    ),
    custom_tooltips = embed_plotly(
      coords,
      species,
      color_scheme = c("#AA0000", "#0055AA", "#118833"),
      tooltip = paste("Species:", species)
    )
  )

  for (p in cases) {
    expect_s3_class(p, "plotly")
    expect_s3_class(plotly::plotly_build(p), "plotly")
  }
})

test_that("embed_plotly handles numeric limit clipping explicitly", {
  testthat::skip_if_not_installed("plotly")

  coords <- cbind(seq_len(5), seq_len(5))
  values <- c(1, 2, 3, 4, 5)

  clipped <- embed_plotly(
    coords,
    values,
    color_scheme = c("#AA0000", "#0055AA"),
    limits = c(2, 4)
  )
  clipped_trace <- plotly::plotly_build(clipped)$x$data[[1]]

  expect_equal(
    as.numeric(clipped_trace$marker$color),
    c(2, 2, 3, 4, 4)
  )
  expect_equal(
    as.character(clipped_trace$text),
    paste0(seq_along(values), ": ", values)
  )

  unclipped <- embed_plotly(
    coords,
    values,
    color_scheme = c("#AA0000", "#0055AA"),
    limits = c(2, 4),
    clip_limit_values = FALSE
  )
  unclipped_trace <- plotly::plotly_build(unclipped)$x$data[[1]]

  expect_equal(
    as.numeric(unclipped_trace$marker$color),
    c(2, 3, 4)
  )
  expect_equal(
    as.character(unclipped_trace$hovertext),
    c("2: 2", "3: 3", "4: 4")
  )
})

test_that("embed_plotly preserves list coordinates and explicit ranges", {
  testthat::skip_if_not_installed("plotly")

  coords <- cbind(c(0, 2, 4), c(10, 20, 30))

  p <- embed_plotly(
    list(coords = coords),
    colors = "#AA0000",
    xlim = c(-1, 5),
    ylim = c(9, 31)
  )
  built <- plotly::plotly_build(p)
  trace <- built$x$data[[1]]

  expect_equal(as.numeric(trace$x), coords[, 1])
  expect_equal(as.numeric(trace$y), coords[, 2])
  expect_equal(built$x$layout$xaxis$range, c(-1, 5))
  expect_equal(built$x$layout$yaxis$range, c(9, 31))
  expect_length(built$x$layout$xaxis$scaleanchor, 0)
  expect_length(built$x$layout$xaxis$scaleratio, 0)
})

test_that("embed_plotly fixes physical units while retaining explicit limits", {
  testthat::skip_if_not_installed("plotly")
  coords <- cbind(c(0, 2, 4), c(10, 20, 30))
  built <- plotly::plotly_build(embed_plotly(
    coords,
    colors = "red",
    fixed_aspect = TRUE,
    xlim = c(1, 3),
    ylim = c(9, 31)
  ))
  expect_identical(built$x$layout$xaxis$scaleanchor, "y")
  expect_identical(built$x$layout$xaxis$scaleratio, 1)
  expect_equal(built$x$layout$xaxis$range, c(1, 3))
  expect_equal(built$x$layout$yaxis$range, c(9, 31))
  expect_equal(as.numeric(built$x$data[[1]]$x), coords[, 1])

  automatic <- plotly::plotly_build(embed_plotly(
    coords,
    colors = "red",
    fixed_aspect = TRUE
  ))
  expect_length(automatic$x$layout$xaxis$range, 0)
  expect_length(automatic$x$layout$yaxis$range, 0)

  equal <- plotly::plotly_build(embed_plotly(
    coords,
    colors = "red",
    equal_axes = TRUE,
    fixed_aspect = TRUE,
    xlim = c(1, 3),
    ylim = c(9, 31)
  ))
  expect_identical(equal$x$layout$xaxis$scaleanchor, "y")
  expect_identical(equal$x$layout$xaxis$scaleratio, 1)
  expect_equal(equal$x$layout$xaxis$range, range(coords))
  expect_equal(equal$x$layout$yaxis$range, range(coords))
})

test_that("embed_plotly validates fixed_aspect", {
  testthat::skip_if_not_installed("plotly")
  expect_error(
    embed_plotly(cbind(1:2, 3:4), fixed_aspect = NA),
    "'fixed_aspect'"
  )
  expect_error(
    embed_plotly(cbind(1:2, 3:4), fixed_aspect = 1),
    "'fixed_aspect'"
  )
})

test_that("embed_plotly equal_axes uses a shared, fixed coordinate system", {
  testthat::skip_if_not_installed("plotly")

  coords <- cbind(c(0, 2, 4), c(10, 20, 30))

  p <- embed_plotly(coords, colors = "#AA0000", equal_axes = TRUE)
  built <- plotly::plotly_build(p)

  expect_equal(built$x$layout$xaxis$range, range(coords))
  expect_equal(built$x$layout$yaxis$range, range(coords))
  expect_identical(built$x$layout$xaxis$scaleanchor, "y")
  expect_identical(built$x$layout$xaxis$scaleratio, 1)
})

test_that("embed_plotly pc_axes writes rotated coordinates to the trace", {
  testthat::skip_if_not_installed("plotly")

  coords <- cbind(
    x = c(0, 1, 4, 6),
    y = c(1, 3, 2, 8)
  )
  rotated <- vizier:::pc_rotate(coords)

  p <- embed_plotly(coords, colors = "#AA0000", pc_axes = TRUE)
  trace <- plotly::plotly_build(p)$x$data[[1]]

  expect_equal(as.numeric(trace$x), rotated[, 1])
  expect_equal(as.numeric(trace$y), rotated[, 2])
})

test_that("embed_plotly exposes direct marker and text colors", {
  testthat::skip_if_not_installed("plotly")

  coords <- cbind(c(0, 2, 4), c(10, 20, 30))
  colors <- c("#AA0000", "#0055AA", "#118833")

  markers <- plotly::plotly_build(embed_plotly(
    coords,
    color_scheme = colors
  ))
  marker_trace <- markers$x$data[[1]]

  expect_identical(marker_trace$mode, "markers")
  expect_equal(as.character(marker_trace$marker$color), colors)
  expect_false(markers$x$layout$showlegend)

  text <- plotly::plotly_build(embed_plotly(
    coords,
    colors = colors,
    text = c("a", "b", "c")
  ))
  text_trace <- text$x$data[[1]]

  expect_identical(text_trace$mode, "text")
  expect_equal(as.character(text_trace$text), c("a", "b", "c"))
  expect_equal(as.character(text_trace$textfont$color), colors)
  expect_equal(as.character(text_trace$hovertext), c("1: a", "2: b", "3: c"))
})

test_that("plotly helpers handle scalar color scales and empty hover labels", {
  colorscale <- vizier:::plotly_colorscale("#AA0000")

  expect_equal(colorscale, list(list(0, "#AA0000"), list(1, "#AA0000")))
  expect_equal(vizier:::plotly_hover_text(3), c("1: ", "2: ", "3: "))
})

test_that("embed_plotly uses the resolved Viridis scale and numeric text mode", {
  testthat::skip_if_not_installed("plotly")

  coords <- cbind(1:3, 4:6)
  values <- c(1, 2, 3)
  built <- plotly::plotly_build(embed_plotly(coords, values))
  trace <- built$x$data[[1]]
  text_built <- plotly::plotly_build(embed_plotly(
    coords,
    values,
    text = c("one", "two", "three")
  ))
  text_trace <- text_built$x$data[[1]]

  expect_equal(
    vapply(trace$marker$colorscale, `[[`, character(1), 2),
    grDevices::hcl.colors(15, palette = "Viridis")
  )
  expect_identical(text_trace$mode, "text")
  expect_equal(as.character(text_trace$text), c("one", "two", "three"))
  expect_equal(
    as.character(text_trace$textfont$color),
    vizier:::resolve_colors(values, NULL, n = 3)$colors
  )
  expect_equal(
    as.character(text_trace$hovertext),
    c("1: one", "2: two", "3: three")
  )
})

test_that("embed_plotly keeps identity colors out of default hover content", {
  testthat::skip_if_not_installed("plotly")

  built <- plotly::plotly_build(embed_plotly(
    cbind(1:2, 3:4),
    colors = c("#AA0000", "#0055AA")
  ))
  trace <- built$x$data[[1]]

  expect_equal(as.character(trace$hovertext), c("1: ", "2: "))
})

test_that("embed_plotly validates tooltip length at its public boundary", {
  testthat::skip_if_not_installed("plotly")

  expect_error(
    embed_plotly(cbind(1:2, 3:4), tooltip = letters[1:3]),
    "length 1"
  )
})

test_that("Plotly translates R colors across marks and scales", {
  skip_if_not_installed("plotly")
  xy <- cbind(1:4, 4:1)
  colors <- c("steelblue3", "grey50", "green", "purple")
  hex <- c("#4F94CD", "#7F7F7F", "#00FF00", "#A020F0")
  trace <- function(...) plotly::plotly_build(embed_plotly(xy, ...))$x$data[[1]]
  expect_equal(as.vector(trace(colors = colors)$marker$color), hex)
  expect_equal(as.vector(trace(color_scheme = colors)$marker$color), hex)
  expect_equal(
    as.vector(trace(factor(colors), text = letters[1:4])$textfont$color),
    hex
  )
  numeric <- trace(1:4, color_scheme = colors, num_colors = 4)
  expect_true(numeric$marker$showscale)
  expect_equal(vapply(numeric$marker$colorscale, `[[`, "", 2), hex)
  text <- trace(1:4, color_scheme = colors, num_colors = 4, text = letters[1:4])
  expect_equal(as.vector(text$textfont$color), hex)
  expect_null(text$marker$showscale)
  css <- "rgba(1,2,3,0.4)"
  expect_equal(as.vector(trace(colors = css)$marker$color), rep(css, 4))
})

test_that("Plotly splits numeric labels with alpha, missing rows and click IDs intact", {
  skip_if_not_installed("plotly")
  xy <- cbind(1:4, 4:1)
  groups <- factor(c("1", "9", NA, "1"), levels = c("9", "1"))
  colors <- c("1" = "#FF000040", "9" = "#00FF00C0")
  incident <- data.frame(from = 2L, to = 3L)
  for (labels in list(NULL, letters[1:4])) {
    p <- embed_plotly(
      xy,
      groups,
      color_scheme = colors,
      alpha_scale = 0.5,
      text = labels,
      overlays = incident,
      overlay_mode = "incident"
    )
    traces <- plotly::plotly_build(p)$x$data
    expect_equal(vapply(traces[2:3], `[[`, "", "name"), c("9", "1"))
    for (t in traces[2:3]) {
      rows <- which(groups == t$name)
      expect_equal(as.integer(t$customdata), rows)
      expect_equal(as.numeric(t$x), xy[rows, 1])
      expect_equal(
        as.character(t$hovertext),
        paste0(rows, ": ", if (is.null(labels)) groups[rows] else labels[rows])
      )
      if (is.null(labels)) {
        expect_equal(t$marker$color, colors[[t$name]])
        expect_equal(t$marker$opacity, 0.5)
      } else {
        expect_equal(t$textfont$color, colors[[t$name]])
        expect_equal(t$opacity, 0.5)
      }
    }
    expect_equal(diff(p$jsHooks$render[[1]]$data$offsets), c(0, 1, 1, 0))
    expect_identical(traces[[4]]$mode, "none")
  }
})

test_that("missing Plotly marks leave coordinates and edges available without empty guides", {
  skip_if_not_installed("plotly")
  xy <- cbind(1:3, 3:1)
  edges <- data.frame(from = 1L, to = 3L)
  for (x in list(
    factor(rep(NA, 3)),
    factor(rep(NA, 3), levels = "a"),
    rep(NA_character_, 3),
    rep(NA_real_, 3)
  )) {
    p <- plotly::plotly_build(embed_plotly(xy, x, overlays = edges))
    expect_false(p$x$layout$showlegend)
    expect_equal(as.numeric(p$x$data[[1]]$x), c(1, 3, NA))
    expect_identical(p$x$data[[2]]$mode, "none")
    expect_equal(as.numeric(p$x$data[[2]]$x), c(1, 3))
  }
  for (x in list(c(NA, 2, NA), c(NA, "green", NA), factor(c(NA, "a", NA)))) {
    for (label in list(NULL, letters[1:3])) {
      p <- plotly::plotly_build(embed_plotly(
        xy,
        x,
        text = label,
        tooltip = letters[1:3]
      ))
      expect_equal(as.numeric(p$x$data[[1]]$x), 2)
      expect_equal(as.character(p$x$data[[1]]$hovertext), "2: b")
    }
  }
})

test_that("Plotly strokes use CSS decimal points independently of OutDec", {
  skip_if_not_installed("plotly")
  xy <- cbind(1:4, c(2, 3, 1, 4))
  edges <- data.frame(from = 1:3, to = 2:4, weight = c(0, .5, 1))
  stroke <- function(overlay, mode = "all") {
    p <- embed_plotly(xy, overlays = overlay, overlay_mode = mode)
    traces <- plotly::plotly_build(p)$x$data
    vapply(traces[-length(traces)], function(t) t$line$color, "")
  }
  old <- options(OutDec = ",")
  on.exit(options(old))
  expect_equal(stroke(edges), "rgba(64,64,64,0.25)")
  expect_equal(
    stroke(edges, "incident"),
    "rgba(64,64,64,0.7)"
  )
  expect_equal(
    stroke(prepare_overlay(xy, edges, alpha = "weight", alpha_bins = 3)),
    paste0("rgba(64,64,64,", c("0.01", "0.13", "0.25"), ")")
  )
  expect_identical(getOption("OutDec"), ",")
})

test_that("displayed Plotly names never determine group colors", {
  skip_if_not_installed("plotly")
  xy <- cbind(1:4, 4:1)
  groups <- c("a\nb", "a<br />b", NA, "a\nb")
  colors <- c("a\nb" = "#DD000060", "a<br />b" = "#0000DD90")
  for (label in list(NULL, letters[1:4])) {
    for (other in c("c", "a<br />b")) {
      groups[2] <- other
      names(colors)[2] <- other
      f <- factor(groups, levels = c(other, "unused", "a\nb"))
      p <- embed_plotly(
        xy,
        f,
        text = label,
        color_scheme = colors,
        overlays = data.frame(from = 1, to = 2),
        overlay_mode = "incident"
      )
      for (trace in p$x$data[2:3]) {
        rows <- as.integer(trace$customdata)
        expect_true(length(rows) > 0)
        actual <- if (is.null(label)) {
          trace$marker$color
        } else {
          trace$textfont$color
        }
        expect_identical(actual, colors[[groups[rows[1]]]])
        expect_identical(rows, which(groups == groups[rows[1]]))
      }
    }
  }
})

test_that("missing Plotly colors can be shown without changing the scale or graph", {
  skip_if_not_installed("plotly")
  xy <- cbind(1:4, 4:1)
  edges <- data.frame(from = 1:3, to = 2:4)
  for (label in list(NULL, letters[1:4])) {
    for (x in list(c(1, NA, 3, 4), c("a", NA, "b", "a"))) {
      p <- embed_plotly(
        xy,
        x,
        text = label,
        cex = 2,
        show_axes = FALSE,
        fixed_aspect = TRUE,
        NA_color = "green",
        limits = c(1, 3),
        clip_limit_values = FALSE,
        overlays = edges,
        overlay_mode = "incident"
      )
      expect_false(p$x$layout$xaxis$visible)
      expect_false(p$x$layout$yaxis$visible)
      expect_equal(p$x$layout$xaxis$scaleanchor, "y")
      traces <- p$x$data[-1]
      ids <- as.integer(unlist(lapply(traces, `[[`, "customdata")))
      expect_identical(sort(ids), if (is.numeric(x)) 1:3 else 1:4)
      replacement <- Filter(
        function(t) identical(as.integer(t$customdata), 2L),
        traces
      )[[1]]
      expect_false(replacement$showlegend)
      expect_match(as.character(replacement$hovertext), "^2: ")
      if (is.null(label)) {
        expect_equal(as.character(replacement$marker$color), "#00FF00")
        if (is.numeric(x)) expect_true(traces[[1]]$marker$showscale)
      } else {
        expect_equal(as.character(replacement$textfont$color), "#00FF00")
        expect_equal(replacement$textfont$size, 24)
      }
    }
  }
  for (x in list(
    rep(NA_real_, 4),
    rep(NA_character_, 4),
    c("red", NA, "blue", "red")
  )) {
    p <- plotly::plotly_build(embed_plotly(xy, x, NA_color = "black"))
    expect_false(p$x$layout$showlegend)
    t <- Filter(function(t) t$mode == "markers", p$x$data)[[1]]
    expect_equal(as.numeric(t$x), 1:4)
    expect_false(isTRUE(t$marker$showscale))
  }
})

test_that("Plotly text size scales in every color mode", {
  skip_if_not_installed("plotly")
  for (x in list(1:2, c("a", "b"), c("red", "green"))) {
    for (size in c(0.5, 1, 2)) {
      p <- embed_plotly(cbind(1:2, 2:1), x, text = c("A", "B"), cex = size)
      for (t in plotly::plotly_build(p)$x$data) {
        expect_equal(t$textfont$size, 12 * size)
      }
    }
  }
})
