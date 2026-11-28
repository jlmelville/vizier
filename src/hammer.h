// Kernel-density edge bundling, adapted from edgebundle 1.0.1 (MIT).
// Copyright (c) 2020 edgebundle authors. See inst/COPYRIGHTS.
#ifndef VIZIER_HAMMER_H
#define VIZIER_HAMMER_H

#include <algorithm>
#include <array>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <stdexcept>
#include <thread>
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

inline void route(Layout layout, Edges edges, PathColumns paths,
                  std::size_t requested_threads, void (*check_interrupt)()) {
  if (edges.size == 0) {
    return;
  }
  const auto extent = endpoint_extent(layout, edges);
  const auto hardware = std::max(1U, std::thread::hardware_concurrency());
  const auto threads = std::clamp<std::size_t>(
      requested_threads, 1, std::min<std::size_t>(hardware, edges.size));
  auto initialize = [&](std::size_t begin, std::size_t end) {
    auto normalize = [&](double v, double origin) {
      return (v - origin) / extent.span * (1 - 2 * padding) + padding;
    };
    for (auto e = begin; e < end; ++e) {
      const int from = edges.from[e] - 1;
      const int to = edges.to[e] - 1;
      const double x0 = normalize(layout.x[from], extent.xmin);
      const double y0 = normalize(layout.y[from], extent.ymin);
      const double x1 = normalize(layout.x[to], extent.xmin);
      const double y1 = normalize(layout.y[to], extent.ymin);
      for (int i = 0; i < samples; ++i) {
        const double t = static_cast<double>(i) / (samples - 1);
        paths.x[e * samples + i] = x0 + t * (x1 - x0);
        paths.y[e * samples + i] = y0 + t * (y1 - y0);
      }
    }
  };
  pforr::parallel_for(edges.size, initialize, threads);

  const auto count = edges.size * samples;
  std::vector<std::uint64_t> grids(threads * cells);
  std::vector<double> density(cells);
  std::vector<GradientCoefficients> field(
      edges.size >= coefficient_min_edges ? cells : 0);
  auto deposit = [&](std::size_t begin, std::size_t end, std::size_t chunk) {
    auto *hist = grids.data() + chunk * cells;
    auto cell = [](double value) {
      return std::clamp(static_cast<int>(value * (grid_size - 1)), 0,
                        grid_size - 1);
    };
    for (auto j = begin; j < end; ++j) {
      ++hist[cell(paths.y[j]) * grid_size + cell(paths.x[j])];
    }
  };
  pforr::parallel_for_indexed(count, deposit, threads);
  for (int iteration = 0; iteration < iterations; ++iteration) {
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
          if (iteration + 1 < iterations) {
            deposit(e * samples, (e + 1) * samples, chunk);
          }
        }
      };
      pforr::parallel_for_indexed(edges.size, update, threads);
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

  auto restore = [&](std::size_t begin, std::size_t end) {
    for (auto i = begin; i < end; ++i) {
      paths.x[i] = (paths.x[i] - padding) / (1 - 2 * padding) * extent.span +
                   extent.xmin;
      paths.y[i] = (paths.y[i] - padding) / (1 - 2 * padding) * extent.span +
                   extent.ymin;
    }
  };
  pforr::parallel_for(count, restore, threads);
}

} // namespace vizier::hammer
#endif
