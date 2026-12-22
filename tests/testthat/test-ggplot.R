test_that("ggplot segments use selected rotated endpoints and preserve point layers", {
  skip_if_not_installed("ggplot2")
  xy <- cbind(c(4, 1, 3, 7), c(2, 8, 1, 2))
  rotated <- vizier:::pc_rotate(xy)
  edges <- data.frame(from = c(1, 4, 2, 4), to = c(4, 2, 4, 4))
  for (label in list(NULL, letters[1:4])) {
    args <- list(
      coords = xy,
      x = c(1, 4, 0, 3),
      pc_axes = TRUE,
      top = 2,
      text = label
    )
    original <- ggplot2::ggplot_build(do.call(embed_ggplot, args))
    p <- do.call(embed_ggplot, c(args, list(overlays = edges)))
    built <- ggplot2::ggplot_build(p)
    expect_identical(built$data[[2]], original$data[[1]])
    expect_false(p$layers[[1]]$inherit.aes)
    expect_false(p$layers[[1]]$show.legend)
    seg <- built$data[[1]][c("x", "y", "xend", "yend")]
    expect_equal(as.numeric(seg), c(rotated[2, ], rotated[4, ]))
    empty <- do.call(embed_ggplot, c(args, list(overlays = edges[FALSE, ])))
    expect_identical(ggplot2::ggplot_build(empty)$data, original$data)
  }
})

test_that("embed_ggplot reports its optional dependency clearly", {
  testthat::local_mocked_bindings(
    requireNamespace = function(package, quietly = FALSE) FALSE,
    .package = "base"
  )

  expect_error(
    embed_ggplot(cbind(1, 2)),
    'Package "ggplot2" must be installed to use embed_ggplot\\(\\).',
    fixed = FALSE
  )
})

test_that("embed_ggplot returns native layers and scales for resolved colors", {
  testthat::skip_if_not_installed("ggplot2")

  coords <- cbind(1:3, 4:6)
  cases <- list(
    discrete = embed_ggplot(
      coords,
      factor(c("a", "b", "a")),
      color_scheme = c(a = "#AA0000", b = "#0055AA")
    ),
    continuous = embed_ggplot(coords, c(1, 2, 3), limits = c(1, 3)),
    identity = embed_ggplot(
      coords,
      colors = c("#AA0000", "#0055AA", "#118833")
    ),
    row = embed_ggplot(coords)
  )

  expected_scale_classes <- c(
    discrete = "ScaleDiscrete",
    continuous = "ScaleContinuous",
    identity = "ScaleDiscreteIdentity",
    row = "ScaleDiscreteIdentity"
  )
  for (name in names(cases)) {
    p <- cases[[name]]
    built <- ggplot2::ggplot_build(p)

    expect_s3_class(p, "ggplot")
    expect_s3_class(p$layers[[1]]$geom, "GeomPoint")
    expect_s3_class(
      p$scales$get_scales("colour"),
      expected_scale_classes[[name]]
    )
    expect_equal(nrow(built$data[[1]]), 3)
  }

  discrete_colors <- ggplot2::ggplot_build(cases$discrete)$data[[1]]$colour
  expect_equal(discrete_colors, c("#AA0000", "#0055AA", "#AA0000"))
  continuous_scale <- cases$continuous$scales$get_scales("colour")
  expect_equal(continuous_scale$limits, c(1, 3))
})

test_that("embed_ggplot renders missing values with the resolved color", {
  testthat::skip_if_not_installed("ggplot2")

  coords <- cbind(1:3, 4:6)
  cases <- list(
    discrete = embed_ggplot(
      coords,
      factor(c("a", NA, "b")),
      NA_color = "grey70"
    ),
    continuous = embed_ggplot(
      coords,
      c(1, NA, 3),
      NA_color = "grey70"
    ),
    identity = embed_ggplot(
      coords,
      colors = c("#AA0000", NA, "#118833"),
      NA_color = "grey70"
    )
  )

  for (p in cases) {
    built <- expect_no_warning(ggplot2::ggplot_build(p))
    expect_identical(built$data[[1]]$colour[[2]], "grey70")
  }
})

test_that("embed_ggplot translates text, coordinates, titles, and hidden axes", {
  testthat::skip_if_not_installed("ggplot2")

  p <- embed_ggplot(
    cbind(c(0, 2, 4), c(10, 20, 30)),
    c(1, 2, 3),
    text = c("one", "two", "three"),
    title = "title",
    sub = "subtitle",
    xlim = c(-1, 5),
    ylim = c(9, 31),
    show_axes = FALSE
  )
  fixed <- embed_ggplot(
    cbind(c(0, 2, 4), c(10, 20, 30)),
    colors = "#AA0000",
    equal_axes = TRUE
  )
  built <- ggplot2::ggplot_build(p)

  expect_s3_class(p$layers[[1]]$geom, "GeomText")
  expect_equal(as.character(built$data[[1]]$label), c("one", "two", "three"))
  expect_identical(p$labels$title, "title")
  expect_identical(p$labels$subtitle, "subtitle")
  expect_equal(p$coordinates$limits$x, c(-1, 5))
  expect_equal(p$coordinates$limits$y, c(9, 31))
  expect_null(p$coordinates$ratio)
  expect_equal(fixed$coordinates$ratio, 1)
  expect_equal(
    fixed$coordinates$limits$x,
    range(c(0, 2, 4, 10, 20, 30))
  )
  expect_equal(
    fixed$coordinates$limits$y,
    range(c(0, 2, 4, 10, 20, 30))
  )
  expect_s3_class(p$theme$axis.text, "element_blank")
  expect_s3_class(p$theme$axis.title, "element_blank")
  expect_s3_class(p$theme$axis.ticks, "element_blank")
})

test_that("embed_ggplot fixes physical units while retaining explicit limits", {
  testthat::skip_if_not_installed("ggplot2")
  coords <- cbind(c(0, 2, 4), c(10, 20, 30))
  p <- embed_ggplot(
    coords,
    colors = "red",
    fixed_aspect = TRUE,
    xlim = c(1, 3),
    ylim = c(9, 31)
  )
  expect_equal(p$coordinates$ratio, 1)
  expect_equal(p$coordinates$limits$x, c(1, 3))
  expect_equal(p$coordinates$limits$y, c(9, 31))
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]), nrow(coords))

  automatic <- embed_ggplot(coords, colors = "red", fixed_aspect = TRUE)
  expect_null(automatic$coordinates$limits$x)
  expect_null(automatic$coordinates$limits$y)

  equal <- embed_ggplot(
    coords,
    colors = "red",
    equal_axes = TRUE,
    fixed_aspect = TRUE,
    xlim = c(1, 3),
    ylim = c(9, 31)
  )
  expect_equal(equal$coordinates$ratio, 1)
  expect_equal(equal$coordinates$limits$x, range(coords))
  expect_equal(equal$coordinates$limits$y, range(coords))
})

test_that("embed_ggplot validates fixed_aspect", {
  testthat::skip_if_not_installed("ggplot2")
  expect_error(
    embed_ggplot(cbind(1:2, 3:4), fixed_aspect = NA),
    "'fixed_aspect'"
  )
  expect_error(
    embed_ggplot(cbind(1:2, 3:4), fixed_aspect = 1),
    "'fixed_aspect'"
  )
})

test_that("embed_ggplot retains only selected numeric rows", {
  testthat::skip_if_not_installed("ggplot2")

  p <- embed_ggplot(cbind(1:4, 5:8), c(2, 9, 9, 1), top = 2)
  built <- ggplot2::ggplot_build(p)

  expect_equal(built$data[[1]]$x, c(2, 3))
})

test_that("ggplot hides missing marks quietly and leaves guide titles to callers", {
  skip_if_not_installed("ggplot2")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (x in list(c("a", NA, "b"), c(1, NA, 3), c("red", NA, "green"))) {
    p <- embed_ggplot(cbind(1:3, 3:1), x)
    expect_no_warning(ggplot2::ggplotGrob(p))
    expect_null(ggplot2::ggplot_build(p)$plot$labels$colour)
    titled <- p + ggplot2::labs(colour = "Species")
    expect_equal(ggplot2::ggplot_build(titled)$plot$labels$colour, "Species")
    for (scale in c(0.5, 1, 2)) {
      labels <- embed_ggplot(
        cbind(1:3, 3:1),
        x,
        text = letters[1:3],
        cex = scale
      )
      expect_no_warning(ggplot2::ggplotGrob(labels))
      expect_equal(
        ggplot2::ggplot_build(labels)$data[[1]]$size,
        rep(3.87 * scale, 3)
      )
    }
  }
})
