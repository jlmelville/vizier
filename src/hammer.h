// Kernel-density edge bundling, adapted from edgebundle 1.0.1 (MIT).
// Copyright (c) 2020 edgebundle authors. See inst/COPYRIGHTS.
#ifndef VIZIER_HAMMER_H
#define VIZIER_HAMMER_H

#include <algorithm>
#include <array>
#include <atomic>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <memory>
#include <stdexcept>
#include <thread>
#include <tuple>
#include <utility>
#include <vector>

#include "pforr.h"

namespace vizier::hammer {
constexpr int samples = 50;
constexpr int iterations = 12;
constexpr int grid_size = 256;
constexpr int cells = grid_size * grid_size;
// At 256 x 256 the cost of rebuilding the field pays off on larger graphs.
// Use one cutoff across thread counts so they all produce the same paths.
constexpr std::size_t coefficient_min_edges = 20000;
constexpr std::size_t grouping_min_edges = 20000;
constexpr std::uint32_t group_bins = 256;
constexpr int shared_iterations = 8;
constexpr double padding = 0.05;

struct Layout {
  const double *x;
  const double *y;
  int rows;
};

struct Edges {
  const int *from;
  const int *to;
  std::size_t size;
};

struct PathColumns {
  double *x;
  double *y;
};

struct Extent {
  double xmin;
  double ymin;
  double span;
};

inline Extent endpoint_extent(Layout layout, Edges edges) {
  double xmin = std::numeric_limits<double>::infinity();
  double ymin = xmin;
  double xmax = -xmin;
  double ymax = -ymin;
  for (std::size_t e = 0; e < edges.size; ++e) {
    for (const int row : {edges.from[e], edges.to[e]}) {
      if (row < 1 || row > layout.rows) {
        throw std::invalid_argument("Hammer endpoint outside coordinate rows");
      }
      const auto x = layout.x[row - 1];
      const auto y = layout.y[row - 1];
      if (!std::isfinite(x) || !std::isfinite(y)) {
        throw std::invalid_argument("Hammer endpoints must be finite");
      }
      xmin = std::min(xmin, x);
      xmax = std::max(xmax, x);
      ymin = std::min(ymin, y);
      ymax = std::max(ymax, y);
    }
  }
  const double span = std::max(xmax - xmin, ymax - ymin);
  if (!std::isfinite(span)) {
    throw std::invalid_argument("Hammer coordinate span exceeds numeric range");
  }
  return {xmin, ymin, span == 0 ? 1.0 : span};
}

inline void gaussian_blur(std::vector<double> &density, double sigma,
                          std::size_t threads) {
  if (sigma < 0.5) {
    return;
  }
  const auto radius = static_cast<int>(std::ceil(3 * sigma));
  std::vector<double> kernel(2 * radius + 1);
  double sum = 0;
  for (int i = -radius; i <= radius; ++i) {
    kernel[i + radius] = std::exp(-(i * i) / (2 * sigma * sigma));
    sum += kernel[i + radius];
  }
  for (auto &k : kernel) {
    k /= sum;
  }
  std::vector<double> horizontal(cells);
  // Each kernel tap updates a contiguous row. Every pixel still accumulates
  // its taps from left to right, then from top to bottom.
  auto convolve_x = [&](std::size_t first, std::size_t last) {
    std::vector<double> padded(grid_size + 2 * radius);
    for (std::size_t y = first; y < last; ++y) {
      const double *src = density.data() + y * grid_size;
      std::fill_n(padded.begin(), radius, src[0]);
      std::copy_n(src, grid_size, padded.begin() + radius);
      std::fill_n(padded.begin() + radius + grid_size, radius,
                  src[grid_size - 1]);
      double *dst = horizontal.data() + y * grid_size;
      for (int k = 0; k <= 2 * radius; ++k) {
        const double *row = padded.data() + k;
        for (int x = 0; x < grid_size; ++x) {
          dst[x] += row[x] * kernel[k];
        }
      }
    }
  };
  pforr::parallel_for(grid_size, convolve_x, threads);
  auto convolve_y = [&](std::size_t first, std::size_t last) {
    for (int y = static_cast<int>(first); y < static_cast<int>(last); ++y) {
      double *dst = density.data() + y * grid_size;
      std::fill_n(dst, grid_size, 0.0);
      for (int k = -radius; k <= radius; ++k) {
        const double *row =
            horizontal.data() + std::clamp(y + k, 0, grid_size - 1) * grid_size;
        for (int x = 0; x < grid_size; ++x) {
          dst[x] += row[x] * kernel[k + radius];
        }
      }
    }
  };
  pforr::parallel_for(grid_size, convolve_y, threads);
}

inline double bilinear(double top_left, double top_right, double bottom_left,
                       double bottom_right, double fx, double fy) {
  return top_left * (1 - fx) * (1 - fy) + top_right * fx * (1 - fy) +
         bottom_left * (1 - fx) * fy + bottom_right * fx * fy;
}

inline double sample_density(const double *density, double x, double y) {
  const auto col = static_cast<int>(std::floor(x));
  const auto row = static_cast<int>(std::floor(y));
  const double fx = x - col;
  const double fy = y - row;
  const auto left = std::clamp(col, 0, grid_size - 1);
  const auto right = std::clamp(col + 1, 0, grid_size - 1);
  const auto top = std::clamp(row, 0, grid_size - 1) * grid_size;
  const auto bottom = std::clamp(row + 1, 0, grid_size - 1) * grid_size;
  return bilinear(density[top + left], density[top + right],
                  density[bottom + left], density[bottom + right], fx, fy);
}

inline double sample_cell(const double *cell, double fx, double fy) {
  return bilinear(cell[0], cell[1], cell[grid_size], cell[grid_size + 1], fx,
                  fy);
}

inline std::pair<double, double> density_gradient(const double *density,
                                                  double x, double y) {
  if (x < 1 || y < 1 || x >= grid_size - 2 || y >= grid_size - 2) {
    return {
        sample_density(density, x + 1, y) - sample_density(density, x - 1, y),
        sample_density(density, x, y + 1) - sample_density(density, x, y - 1)};
  }
  // Subtracting one preserves the fractional part in this interior range.
  // Adding one can round across a binary exponent boundary, so compute the
  // actual fractions for the right and lower samples.
  const int col = static_cast<int>(x);
  const int row = static_cast<int>(y);
  const double fx = x - col;
  const double fy = y - row;
  const double right = x + 1;
  const double below = y + 1;
  const int right_col = static_cast<int>(right);
  const int below_row = static_cast<int>(below);
  const double *cell = density + row * grid_size + col;
  return {sample_cell(density + row * grid_size + right_col, right - right_col,
                      fy) -
              sample_cell(cell - 1, fx, fy),
          sample_cell(density + below_row * grid_size + col, fx,
                      below - below_row) -
              sample_cell(cell - grid_size, fx, fy)};
}

struct GradientCoefficients {
  std::array<double, 2> origin, dx, dy, mixed;
};

inline void build_gradient_field(const double *density,
                                 std::vector<GradientCoefficients> &field) {
  auto gradient_at_node = [&](int cell) {
    return std::array<double, 2>{density[cell + 1] - density[cell - 1],
                                 density[cell + grid_size] -
                                     density[cell - grid_size]};
  };
  for (int y = 1; y < grid_size - 2; ++y) {
    for (int x = 1; x < grid_size - 2; ++x) {
      const int cell = y * grid_size + x;
      const auto top_left = gradient_at_node(cell);
      const auto top_right = gradient_at_node(cell + 1);
      const auto bottom_left = gradient_at_node(cell + grid_size);
      const auto bottom_right = gradient_at_node(cell + grid_size + 1);
      auto &coeff = field[cell];
      coeff.origin = top_left;
      for (int axis = 0; axis < 2; ++axis) {
        coeff.dx[axis] = top_right[axis] - top_left[axis];
        coeff.dy[axis] = bottom_left[axis] - top_left[axis];
        coeff.mixed[axis] =
            (bottom_right[axis] - bottom_left[axis]) - coeff.dx[axis];
      }
    }
  }
}

inline std::pair<double, double>
field_gradient(const GradientCoefficients *field, const double *density,
               double x, double y) {
  if (x < 1 || y < 1 || x >= grid_size - 2 || y >= grid_size - 2) {
    return density_gradient(density, x, y);
  }
  const int col = static_cast<int>(x);
  const int row = static_cast<int>(y);
  const double fx = x - col;
  const double fy = y - row;
  const auto &c = field[row * grid_size + col];
  // Differencing bilinear samples is also bilinear within an interior cell.
  auto evaluate = [&](int axis) {
    return (c.origin[axis] + fx * c.dx[axis]) +
           fy * (c.dy[axis] + fx * c.mixed[axis]);
  };
  return {evaluate(0), evaluate(1)};
}

template <typename Gradient>
inline void update_path(double *x, double *y, const Gradient &sample_gradient,
                        double bandwidth) {
  // Issue independent density reads before applying the vertex updates.
  constexpr int batch_size = 4;
  static_assert((samples - 2) % batch_size == 0);
  auto gradient = [&](int i) {
    return sample_gradient(x[i] * (grid_size - 1), y[i] * (grid_size - 1));
  };
  auto move = [&](int i, const std::pair<double, double> &g) {
    const auto [gx, gy] = g;
    const double norm = std::sqrt(gx * gx + gy * gy);
    if (norm > 1e-12) {
      x[i] += 0.6 * bandwidth * gx / norm;
      y[i] += 0.6 * bandwidth * gy / norm;
    }
  };
  for (int i = 1; i < samples - 1; i += batch_size) {
    const auto g0 = gradient(i);
    const auto g1 = gradient(i + 1);
    const auto g2 = gradient(i + 2);
    const auto g3 = gradient(i + 3);
    move(i, g0);
    move(i + 1, g1);
    move(i + 2, g2);
    move(i + 3, g3);
  }

  std::array<double, samples> sx, sy, length;
  sx.front() = x[0];
  sy.front() = y[0];
  sx.back() = x[samples - 1];
  sy.back() = y[samples - 1];
  for (int i = 1; i < samples - 1; ++i) {
    sx[i] = 0.5 * x[i] + 0.25 * (x[i - 1] + x[i + 1]);
    sy[i] = 0.5 * y[i] + 0.25 * (y[i - 1] + y[i + 1]);
  }
  length[0] = 0;
  for (int i = 1; i < samples; ++i) {
    const double dx = sx[i] - sx[i - 1];
    const double dy = sy[i] - sy[i - 1];
    length[i] = length[i - 1] + std::sqrt(dx * dx + dy * dy);
  }
  int segment = 0;
  for (int i = 0; i < samples; ++i) {
    const double target = length.back() * i / (samples - 1);
    while (segment < samples - 2 && length[segment + 1] < target) {
      ++segment;
    }
    const double dist = length[segment + 1] - length[segment];
    const double t = dist > 0 ? (target - length[segment]) / dist : 0;
    x[i] = sx[segment] + t * (sx[segment + 1] - sx[segment]);
    y[i] = sy[segment] + t * (sy[segment + 1] - sy[segment]);
  }
}

struct Point {
  double x = 0;
  double y = 0;
};

struct Endpoints {
  Point from;
  Point to;
};

inline Endpoints original_edge(Layout layout, Edges edges, std::size_t edge) {
  auto point = [&](int id) {
    return Point{layout.x[id - 1], layout.y[id - 1]};
  };
  return {point(edges.from[edge]), point(edges.to[edge])};
}

inline Endpoints normalize(Endpoints ends, Extent extent) {
  auto point = [&](Point p) {
    return Point{
        (p.x - extent.xmin) / extent.span * (1 - 2 * padding) + padding,
        (p.y - extent.ymin) / extent.span * (1 - 2 * padding) + padding};
  };
  return {point(ends.from), point(ends.to)};
}

inline Endpoints normalized_edge(Layout layout, Edges edges, std::size_t edge,
                                 Extent extent) {
  return normalize(original_edge(layout, edges, edge), extent);
}

inline constexpr auto sample_fractions = [] {
  std::array<double, samples> fractions{};
  for (int i = 0; i < samples; ++i) {
    fractions[i] = static_cast<double>(i) / (samples - 1);
  }
  return fractions;
}();

inline Point straight_point(Endpoints ends, int sample) {
  const double t = sample_fractions[sample];
  return {ends.from.x + t * (ends.to.x - ends.from.x),
          ends.from.y + t * (ends.to.y - ends.from.y)};
}

inline void initialize_path(PathColumns paths, std::size_t edge,
                            Endpoints ends) {
  for (int i = 0; i < samples; ++i) {
    const Point p = straight_point(ends, i);
    paths.x[edge * samples + i] = p.x;
    paths.y[edge * samples + i] = p.y;
  }
}

struct Representative {
  Endpoints ends;
  std::size_t count = 0;
};

struct Membership {
  std::size_t group;
  bool reversed;
};

struct EdgeGroups {
  std::vector<Representative> representatives;
  std::vector<Membership> members;
};

// Each slot stores the cell-pair key and its one-based representative ID.
// Zero is empty. Unordered pairs of two 16-bit cell IDs fit in 32 bits,
// as does the number of distinct pairs. IDs follow input order across rehashes.
class GroupIndex {
public:
  GroupIndex() : slots_(16) {}

  std::size_t find_or_insert(std::uint32_t key, std::size_t next_id) {
    auto pos = position(slots_, key);
    if (slots_[pos] != 0) {
      return static_cast<std::uint32_t>(slots_[pos]) - 1;
    }
    // Grow on insertion so repeated edges cost no additional slots.
    if (next_id >= slots_.size() - slots_.size() / 4) {
      std::vector<std::uint64_t> grown(2 * slots_.size());
      for (const auto entry : slots_) {
        if (entry != 0) {
          grown[position(grown, static_cast<std::uint32_t>(entry >> 32))] =
              entry;
        }
      }
      slots_.swap(grown);
      pos = position(slots_, key);
    }
    slots_[pos] = (static_cast<std::uint64_t>(key) << 32) | (next_id + 1);
    return next_id;
  }

private:
  static_assert(group_bins <= 256);
  std::vector<std::uint64_t> slots_;

  static std::size_t position(const std::vector<std::uint64_t> &slots,
                              std::uint32_t key) {
    // Mix both endpoint cells before indexing a power-of-two table.
    auto hash = key ^ (key >> 16);
    hash *= 0x7feb352dU;
    hash ^= hash >> 15;
    const auto mask = slots.size() - 1;
    auto pos = hash & mask;
    while (slots[pos] != 0 &&
           static_cast<std::uint32_t>(slots[pos] >> 32) != key) {
      pos = (pos + 1) & mask;
    }
    return pos;
  }
};

inline EdgeGroups group_edges(Layout layout, Edges edges, Extent extent) {
  auto cell = [](Point p) {
    return static_cast<std::uint32_t>(p.y * group_bins) * group_bins +
           static_cast<std::uint32_t>(p.x * group_bins);
  };
  EdgeGroups groups;
  groups.members.reserve(edges.size);
  GroupIndex by_pair;
  for (std::size_t e = 0; e < edges.size; ++e) {
    auto ends = normalized_edge(layout, edges, e, extent);
    auto from = cell(ends.from), to = cell(ends.to);
    // Within one cell, align the endpoints by position as well.
    const bool reversed = std::tie(from, ends.from.x, ends.from.y) >
                          std::tie(to, ends.to.x, ends.to.y);
    if (reversed) {
      std::swap(from, to);
      std::swap(ends.from, ends.to);
    }
    const auto key = from * (group_bins * group_bins) + to;
    const auto id = by_pair.find_or_insert(key, groups.representatives.size());
    if (id == groups.representatives.size()) {
      if (id >= edges.size / 3) {
        return {};
      }
      groups.representatives.emplace_back();
    }
    auto &r = groups.representatives[id];
    ++r.count;
    r.ends.from.x += ends.from.x;
    r.ends.from.y += ends.from.y;
    r.ends.to.x += ends.to.x;
    r.ends.to.y += ends.to.y;
    groups.members.push_back({id, reversed});
  }
  for (auto &r : groups.representatives) {
    r.ends.from.x /= r.count;
    r.ends.from.y /= r.count;
    r.ends.to.x /= r.count;
    r.ends.to.y /= r.count;
  }
  return groups;
}

template <typename Update>
inline void schedule_path_updates(std::size_t n_paths, std::size_t threads,
                                  Update &update) {
  constexpr std::size_t block = 128;
  // Keep even slices until there are enough blocks to balance the work.
  if (threads == 1 || n_paths / threads < 8 * block) {
    pforr::parallel_for_indexed(n_paths, update, threads);
    return;
  }

  // Each worker keeps its own integer histogram across blocks. The counter
  // only assigns disjoint paths. The join makes all updates visible.
  std::atomic<std::size_t> next{0};
  auto claim = [&](std::size_t, std::size_t, std::size_t worker) {
    for (;;) {
      const auto begin = next.fetch_add(block, std::memory_order_relaxed);
      if (begin >= n_paths) {
        return;
      }
      update(begin, std::min(begin + block, n_paths), worker);
    }
  };
  pforr::parallel_for_indexed(threads, claim, threads);
}

template <typename Multiplicity>
inline void evolve_paths(PathColumns paths, std::size_t n_paths,
                         int first_iteration, int end_iteration,
                         std::size_t threads, const Multiplicity &multiplicity,
                         void (*check_interrupt)()) {
  std::vector<std::uint64_t> grids(threads * cells);
  std::vector<double> density(cells);
  std::vector<GradientCoefficients> field(
      n_paths >= coefficient_min_edges ? cells : 0);
  auto deposit = [&](std::size_t edge, std::uint64_t *hist) {
    const auto weight = multiplicity(edge);
    auto cell = [](double value) {
      return std::clamp(static_cast<int>(value * (grid_size - 1)), 0,
                        grid_size - 1);
    };
    for (auto j = edge * samples; j < (edge + 1) * samples; ++j) {
      hist[cell(paths.y[j]) * grid_size + cell(paths.x[j])] += weight;
    }
  };
  auto initial_density = [&](std::size_t begin, std::size_t end,
                             std::size_t chunk) {
    auto *hist = grids.data() + chunk * cells;
    for (auto e = begin; e < end; ++e) {
      deposit(e, hist);
    }
  };
  pforr::parallel_for_indexed(n_paths, initial_density, threads);
  for (int iteration = first_iteration; iteration < end_iteration;
       ++iteration) {
    check_interrupt();
    const double bandwidth = 0.05 * std::pow(0.7, iteration);
    std::copy_n(grids.begin(), cells, density.begin());
    for (std::size_t worker = 1; worker < threads; ++worker) {
      for (int i = 0; i < cells; ++i) {
        density[i] += grids[worker * cells + i];
      }
    }
    gaussian_blur(density, bandwidth * grid_size, threads);
    std::fill(grids.begin(), grids.end(), 0);
    // Choose the sampler once per iteration, outside the vertex loop.
    auto advance = [&](const auto &gradient) {
      auto update = [&](std::size_t begin, std::size_t end, std::size_t chunk) {
        for (auto e = begin; e < end; ++e) {
          update_path(paths.x + e * samples, paths.y + e * samples, gradient,
                      bandwidth);
          // The next density field counts these same resampled vertices.
          // Deposit while the path is still in this worker's cache.
          if (iteration + 1 < end_iteration) {
            deposit(e, grids.data() + chunk * cells);
          }
        }
      };
      schedule_path_updates(n_paths, threads, update);
    };
    if (field.empty()) {
      advance([&](double x, double y) {
        return density_gradient(density.data(), x, y);
      });
    } else {
      build_gradient_field(density.data(), field);
      advance([&](double x, double y) {
        return field_gradient(field.data(), density.data(), x, y);
      });
    }
  }
}

inline void initialize_from_groups(Layout layout, Edges edges, Extent extent,
                                   const EdgeGroups &groups, PathColumns paths,
                                   std::size_t threads,
                                   void (*check_interrupt)()) {
  const auto &reps = groups.representatives;
  // initialize_path writes every coordinate in the worker that owns it.
  const auto count = reps.size() * samples;
  std::unique_ptr<double[]> x(new double[count]), y(new double[count]);
  PathColumns shared{x.get(), y.get()};
  auto initialize = [&](std::size_t begin, std::size_t end) {
    for (auto g = begin; g < end; ++g) {
      initialize_path(shared, g, reps[g].ends);
    }
  };
  pforr::parallel_for(reps.size(), initialize, threads);
  evolve_paths(
      shared, reps.size(), 0, shared_iterations, threads,
      [&](std::size_t g) { return reps[g].count; }, check_interrupt);

  // Compute the displacement from each representative's straight line once.
  auto displacements = [&](std::size_t begin, std::size_t end) {
    for (auto g = begin; g < end; ++g) {
      for (int j = 1; j < samples - 1; ++j) {
        const auto point = straight_point(reps[g].ends, j);
        const auto k = g * samples + j;
        shared.x[k] -= point.x;
        shared.y[k] -= point.y;
      }
    }
  };
  pforr::parallel_for(reps.size(), displacements, threads);

  // Each original edge keeps its own endpoints and orientation.
  auto expand = [&](std::size_t begin, std::size_t end) {
    for (auto e = begin; e < end; ++e) {
      const auto ends = normalized_edge(layout, edges, e, extent);
      const auto [group, reversed] = groups.members[e];
      const auto first = e * samples;
      paths.x[first] = ends.from.x;
      paths.y[first] = ends.from.y;
      for (int i = 1; i < samples - 1; ++i) {
        const int j = reversed ? samples - 1 - i : i;
        const auto p = straight_point(ends, i);
        const auto k = group * samples + j;
        paths.x[first + i] = p.x + shared.x[k];
        paths.y[first + i] = p.y + shared.y[k];
      }
      paths.x[first + samples - 1] = ends.to.x;
      paths.y[first + samples - 1] = ends.to.y;
    }
  };
  pforr::parallel_for(edges.size, expand, threads);
}

inline std::size_t worker_count(std::size_t requested, std::size_t edges) {
  const auto hardware = std::max(1U, std::thread::hardware_concurrency());
  return std::max<std::size_t>(
      1, std::min({requested, edges, static_cast<std::size_t>(hardware)}));
}

// The density field uses a global bandwidth. On short edges even one step
// can exceed the entire chord. Scale the finished bend as a unit to preserve
// its shape and leave the density seen by every other path unchanged.
inline void finish_path(double *x, double *y, Endpoints original,
                        Extent extent) {
  if (original.from.x == original.to.x && original.from.y == original.to.y) {
    initialize_path({x, y}, 0, original);
    return;
  }
  x[0] = original.from.x;
  y[0] = original.from.y;
  x[samples - 1] = original.to.x;
  y[samples - 1] = original.to.y;

  // Work in normalized units so squared distances cannot overflow.
  const auto ends = normalize(original, extent);
  double max_sq = 0;
  for (int i = 1; i < samples - 1; ++i) {
    const auto p = straight_point(ends, i);
    const double u = x[i] - p.x;
    const double v = y[i] - p.y;
    max_sq = std::max(max_sq, u * u + v * v);
  }
  const double ux = ends.to.x - ends.from.x;
  const double uy = ends.to.y - ends.from.y;
  constexpr double max_bend = 0.25;
  const double limit_sq = (ux * ux + uy * uy) * max_bend * max_bend;
  if (max_sq > limit_sq) {
    const double scale = std::sqrt(limit_sq / max_sq);
    for (int i = 1; i < samples - 1; ++i) {
      const auto p = straight_point(ends, i);
      const auto q = straight_point(original, i);
      x[i] = q.x + scale * (x[i] - p.x) / (1 - 2 * padding) * extent.span;
      y[i] = q.y + scale * (y[i] - p.y) / (1 - 2 * padding) * extent.span;
    }
    return;
  }
  for (int i = 1; i < samples - 1; ++i) {
    x[i] = (x[i] - padding) / (1 - 2 * padding) * extent.span + extent.xmin;
    y[i] = (y[i] - padding) / (1 - 2 * padding) * extent.span + extent.ymin;
  }
}

inline void route(Layout layout, Edges edges, PathColumns paths,
                  std::size_t requested_threads, bool allow_grouping,
                  void (*check_interrupt)()) {
  if (edges.size == 0) {
    return;
  }
  const auto extent = endpoint_extent(layout, edges);
  if (edges.size == 1) {
    const auto ends = original_edge(layout, edges, 0);
    initialize_path(paths, 0, ends);
    paths.x[samples - 1] = ends.to.x;
    paths.y[samples - 1] = ends.to.y;
    return;
  }
  const auto threads = worker_count(requested_threads, edges.size);
  int first_iteration = 0;
  if (allow_grouping && edges.size >= grouping_min_edges) {
    auto groups = group_edges(layout, edges, extent);
    if (!groups.representatives.empty()) {
      initialize_from_groups(layout, edges, extent, groups, paths, threads,
                             check_interrupt);
      first_iteration = shared_iterations;
    }
  }
  if (first_iteration == 0) {
    auto initialize = [&](std::size_t begin, std::size_t end) {
      for (auto e = begin; e < end; ++e) {
        initialize_path(paths, e, normalized_edge(layout, edges, e, extent));
      }
    };
    pforr::parallel_for(edges.size, initialize, threads);
  }

  evolve_paths(
      paths, edges.size, first_iteration, iterations, threads,
      [](std::size_t) { return 1U; }, check_interrupt);
  auto finish = [&](std::size_t begin, std::size_t end) {
    for (auto e = begin; e < end; ++e) {
      finish_path(paths.x + e * samples, paths.y + e * samples,
                  original_edge(layout, edges, e), extent);
    }
  };
  pforr::parallel_for(edges.size, finish, threads);
}

} // namespace vizier::hammer
#endif
