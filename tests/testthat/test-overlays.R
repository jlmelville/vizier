test_that("rank selection removes self by ID and preserves distinct tied neighbors", {
  nn <- list(
    idx = rbind(c(2, 1, 2, 3), c(2, 2, 3, 1), c(3, 1, 2, 2), rep(4, 4)),
    dist = rbind(c(0, 0, 0, 2), c(0, 0, 1, 2), c(0, 1, 1, 1), rep(0, 4))
  )
  all <- embed_edges(nn)
  expect_identical(all$from, rep(1:3, each = 2))
  expect_identical(all$to, c(2L, 3L, 3L, 1L, 1L, 2L))
  expect_identical(all$rank, rep(1:2, 3))
  expect_equal(all$distance, c(0, 2, 1, 2, 1, 1))
  expect_identical(attr(all, "n_vertices"), 4L)
  expect_identical(embed_edges(nn, "nearest")$to, c(2L, 3L, 1L))
  expect_identical(embed_edges(nn, "furthest")$to, c(3L, 1L, 2L))
  expect_identical(embed_edges(nn, k = 1)$to, embed_edges(nn, "nearest")$to)
  expect_error(embed_edges(nn, "furthest", 2), "Row 4")
  nn <- list(idx = nn$idx[1:3, ])
  expect_identical(embed_edges(nn, "furthest", 2)$rank, rep(2L, 3))
  expect_false("distance" %in% names(embed_edges(nn)))
  expect_identical(nrow(embed_edges(list(idx = matrix(1L)))), 0L)
})

test_that("invalid ranks, distances and indices are rejected", {
  nn <- list(idx = rbind(c(1, 2), c(2, 1)))
  expect_error(embed_edges(list()), "'idx'")
  expect_error(embed_edges(nn, "nearest", 1), "'k'")
  expect_error(embed_edges(nn, k = 1.5), "'k'")
  expect_error(embed_edges(list(idx = matrix(0))), "row IDs")
  expect_error(embed_edges(list(idx = matrix(1.5))), "row IDs")
  nn$dist <- matrix(1:2)
  expect_error(embed_edges(nn), "matching 'idx'")
  nn$dist <- rbind(c(2, 1), c(0, 1))
  expect_error(embed_edges(nn), "ranked in row 1")
})

test_that("sparse graphs provide unique undirected weights and retain isolates", {
  skip_if_not_installed("Matrix")
  g <- Matrix::sparseMatrix(
    i = c(1, 2, 3, 1, 2),
    j = c(2, 3, 3, 4, 2),
    x = c(0.5, 0.2, 1, 0, 1),
    dims = c(4, 4),
    symmetric = TRUE
  )
  edges <- embed_edges(g)
  expect_identical(edges$from, 1:2)
  expect_identical(edges$to, 2:3)
  expect_equal(edges$weight, c(0.5, 0.2))
  expect_identical(attr(edges, "n_vertices"), 4L)
  expect_error(embed_edges(g, "nearest"), "Sparse graphs")
  expect_error(embed_edges(g, k = 1), "Sparse graphs")
  expect_error(embed_edges(Matrix::triu(g)), "symmetric")
  expect_identical(embed_edges(methods::as(g, "generalMatrix")), edges)
})

test_that("plotters validate endpoint IDs against original coordinate rows", {
  xy <- cbind(1:4, 4:1)
  expect_error(embed_plot(xy, overlays = list()), "edge table")
  expect_error(
    embed_plot(xy, overlays = data.frame(from = 0, to = 2)),
    "row IDs"
  )
  expect_error(
    embed_plot(xy, overlays = embed_edges(list(idx = matrix(1)))),
    "observation count"
  )
})

test_that("sparse column order preserves IDs and falls back for irregular edges", {
  edges <- data.frame(from = c(1L, 2L, 1L), to = c(3L, 3L, 4L))
  keep <- rep(TRUE, 4)
  pairs <- function(x, visible = keep) vizier:::overlay_pairs(x, 4L, visible)
  expect_identical(pairs(edges), transform(edges, edge_id = 1:3))
  expect_identical(pairs(edges, c(TRUE, FALSE, TRUE, TRUE))$edge_id, c(1L, 3L))

  # A reversed duplicate after a loop must retain its earliest input ID.
  mixed <- rbind(edges[3L, ], c(2L, 2L), c(3L, 1L), edges)
  found <- pairs(mixed)
  expect_identical(found$edge_id, c(1L, 3L, 5L))
  expect_identical(found$from, c(1L, 1L, 2L))
  expect_identical(found$to, c(4L, 3L, 3L))
  expect_error(pairs(transform(edges, from = c(1L, 2L, NA_integer_))), "'from'")
  expect_error(pairs(transform(edges, to = c(3L, 3L, 5L))), "'to'")
})

test_that("sparse edge weights are finite after combining entries and dropping loops", {
  skip_if_not_installed("Matrix")
  graph <- function(x) {
    Matrix::sparseMatrix(
      i = c(1, 1, 2, 2),
      j = c(1, 2, 3, 3),
      x = c(NA_real_, x, 1, -1),
      symmetric = TRUE,
      dims = c(4, 4),
      repr = "T"
    )
  }
  for (x in c(NA_real_, NaN, Inf, -Inf)) {
    expect_error(embed_edges(graph(x)), "finite")
  }
  edges <- embed_edges(graph(0.5))
  expect_identical(edges$weight, 0.5)
  expect_identical(attr(edges, "n_vertices"), 4L)
})

test_that("rank cutoffs still validate the unused tail of each row", {
  nn <- list(idx = rbind(c(1, 2, 3), c(2, 1, 3), c(3, 2, 1)))
  nn$dist <- rbind(0:2, c(0, 2, 1), 0:2)
  expect_error(embed_edges(nn, "nearest"), "ranked in row 2")
  nn$idx[3, 3] <- 4
  expect_error(embed_edges(nn, k = 1), "row IDs")
})
