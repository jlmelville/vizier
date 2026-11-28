#include <Rcpp.h>

#include "hammer.h"

// [[Rcpp::export(rng = false)]]
Rcpp::DataFrame hammer_paths(const Rcpp::NumericMatrix &coords,
                             const Rcpp::IntegerVector &from,
                             const Rcpp::IntegerVector &to,
                             const Rcpp::IntegerVector &edge_id, int n_threads,
                             bool allow_grouping) {
  namespace hammer = vizier::hammer;
  const auto edges = from.size();
  if (coords.ncol() != 2 || edges != to.size() || edges != edge_id.size() ||
      n_threads < 0 || edges > R_XLEN_T_MAX / hammer::samples) {
    Rcpp::stop("Invalid Hammer routing input");
  }
  const auto count = edges * hammer::samples;
  Rcpp::NumericVector x(Rcpp::no_init(count)), y(Rcpp::no_init(count));
  hammer::route({coords.begin(), coords.begin() + coords.nrow(), coords.nrow()},
                {from.begin(), to.begin(), static_cast<std::size_t>(edges)},
                {x.begin(), y.begin()}, n_threads, allow_grouping,
                Rcpp::checkUserInterrupt);
  Rcpp::IntegerVector ids(Rcpp::no_init(count));
  int *out = ids.begin();
  const int *input_ids = edge_id.begin();
  auto fill_ids = [&](std::size_t begin, std::size_t end) {
    for (auto e = begin; e < end; ++e) {
      std::fill_n(out + e * hammer::samples, hammer::samples, input_ids[e]);
    }
  };
  pforr::parallel_for(edges, fill_ids, hammer::worker_count(n_threads, edges),
                      4096);
  return Rcpp::DataFrame::create(Rcpp::_["x"] = x, Rcpp::_["y"] = y,
                                 Rcpp::_["edge_id"] = ids);
}

// Sparse Matrix upper triangles arrive in column order, then row order.
// [[Rcpp::export(rng = false)]]
bool ordered_overlay_edges(const Rcpp::IntegerVector &from,
                           const Rcpp::IntegerVector &to, int n) {
  const auto edges = from.size();
  if (edges != to.size()) {
    return false;
  }
  const int *rows = from.begin(), *cols = to.begin();
  int last_row = 0, last_col = 0;
  for (R_xlen_t i = 0; i < edges; ++i) {
    const auto row = rows[i], col = cols[i];
    if (row < 1 || col > n || row >= col || col < last_col ||
        (col == last_col && row <= last_row)) {
      return false;
    }
    last_row = row;
    last_col = col;
  }
  return true;
}
