library(vizier)

xy <- as.matrix(iris[1:24, 1:2])
edges <- data.frame(
  from = 1:12,
  to = 13:24,
  weight = seq(0, 1, length.out = 12)
)
serial <- prepare_overlay(xy, edges, alpha = "weight")
parallel <- prepare_overlay(xy, edges, alpha = "weight", n_threads = 3L)
stopifnot(
  identical(serial$paths, parallel$paths),
  identical(parallel$paths$edge_id, rep(seq_len(nrow(edges)), each = 50L))
)
