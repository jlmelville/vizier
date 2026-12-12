#include "hammer.h"

#include <algorithm>
#include <array>
#include <cmath>
#include <cstdlib>
#include <cstring>
#include <vector>

namespace {
bool check_gaussian_blur() {
  namespace hammer = vizier::hammer;
  constexpr int side = hammer::grid_size;
  std::vector<double> input(hammer::cells);
  for (int i = 0; i < hammer::cells; ++i) {
    input[i] = (i % 17 == 0) ? (i % 199) + 0.25 : 0.0;
  }

  // A scalar two-pass reference also exercises the replicated borders.
  constexpr int radius = 3;
  std::array<double, 2 * radius + 1> weights{};
  double sum = 0;
  for (int k = -radius; k <= radius; ++k) {
    weights[k + radius] = std::exp(-0.5 * k * k);
    sum += weights[k + radius];
  }
  for (double &weight : weights) {
    weight /= sum;
  }
  auto convolve = [&](const std::vector<double> &source, bool horizontal) {
    std::vector<double> result(hammer::cells);
    for (int y = 0; y < side; ++y) {
      for (int x = 0; x < side; ++x) {
        double value = 0;
        for (int k = -radius; k <= radius; ++k) {
          const int xx = horizontal ? std::clamp(x + k, 0, side - 1) : x;
          const int yy = horizontal ? y : std::clamp(y + k, 0, side - 1);
          value += source[yy * side + xx] * weights[k + radius];
        }
        result[y * side + x] = value;
      }
    }
    return result;
  };
  const auto expected = convolve(convolve(input, true), false);
  for (const auto threads : {1, 3}) {
    auto actual = input;
    hammer::gaussian_blur(actual, 0.49, threads);
    if (actual != input) {
      return false;
    }
    hammer::gaussian_blur(actual, 1.0, threads);
    if (std::memcmp(actual.data(), expected.data(),
                    expected.size() * sizeof(double)) != 0) {
      return false;
    }
  }
  return true;
}

bool check_group_index() {
  vizier::hammer::GroupIndex index;
  // Include both end keys and force several growths and probe collisions.
  constexpr std::uint32_t count = 4096;
  auto key = [](std::uint32_t i) { return i == 0 ? 0U : ~(65537U * (i - 1)); };
  for (std::uint32_t i = 0; i < count; ++i) {
    if (index.find_or_insert(key(i), i) != i ||
        index.find_or_insert(key(i / 2), i + 1) != i / 2) {
      return false;
    }
  }
  for (std::uint32_t i = count; i > 0; --i) {
    if (index.find_or_insert(key(i - 1), count) != i - 1) {
      return false;
    }
  }
  return true;
}

bool check_grouped_initialization() {
  namespace hammer = vizier::hammer;
  // Two cell pairs, four edges in one and two in the other. The unused
  // coordinate lies far outside the endpoint extent.
  const std::array<double, 5> x{0, 1, 0.0001, 0.9999, 1e200};
  const std::array<double, 5> y{0, 0.8, 0.0002, 0.8001, -1e200};
  const std::array<int, 6> from{1, 4, 3, 2, 1, 3}, to{2, 3, 4, 1, 3, 1};
  const hammer::Layout layout{x.data(), y.data(), 5};
  const hammer::Edges edges{from.data(), to.data(), from.size()};
  const auto extent = hammer::endpoint_extent(layout, edges);
  const auto groups = hammer::group_edges(layout, edges, extent);
  if (groups.representatives.size() != 2 || groups.members.size() != 6 ||
      groups.representatives[0].count != 4 ||
      groups.representatives[1].count != 2 || !groups.members[1].reversed ||
      groups.members[4].reversed || !groups.members[5].reversed) {
    return false;
  }
  if (!hammer::group_edges(layout, {from.data(), to.data(), 5}, extent)
           .representatives.empty()) {
    return false;
  }

  // Route one copy of the representative for each member as an independent
  // check that a shared path deposits the density of all its members.
  std::vector<double> xref(edges.size * hammer::samples), yref(xref.size());
  hammer::PathColumns reference{xref.data(), yref.data()};
  for (std::size_t e = 0; e < edges.size; ++e) {
    hammer::initialize_path(
        reference, e, groups.representatives[groups.members[e].group].ends);
  }
  hammer::evolve_paths(
      reference, edges.size, 0, hammer::shared_iterations, 1,
      [](std::size_t) { return 1U; }, [] {});
  std::vector<double> gx(xref.size()), gy(xref.size());
  hammer::initialize_from_groups(layout, edges, extent, groups,
                                 {gx.data(), gy.data()}, 3, [] {});
  for (std::size_t e = 0; e < edges.size; ++e) {
    const auto ends = hammer::normalized_edge(layout, edges, e, extent);
    const auto [group, reversed] = groups.members[e];
    const auto first = e * hammer::samples;
    if (gx[first] != ends.from.x || gy[first] != ends.from.y ||
        gx[first + hammer::samples - 1] != ends.to.x ||
        gy[first + hammer::samples - 1] != ends.to.y) {
      return false;
    }
    for (int i = 1; i < hammer::samples - 1; ++i) {
      const int j = reversed ? hammer::samples - 1 - i : i;
      const auto p = hammer::straight_point(ends, i);
      const auto q =
          hammer::straight_point(groups.representatives[group].ends, j);
      if (gx[first + i] != p.x + (xref[first + j] - q.x) ||
          gy[first + i] != p.y + (yref[first + j] - q.y)) {
        return false;
      }
    }
  }
  return true;
}

bool check_path_scheduling() {
  namespace hammer = vizier::hammer;
  // Three workers, eight blocks each and a final block of just one path.
  constexpr std::size_t count = 3 * 8 * 128 + 1;
  auto run = [](std::size_t threads) {
    std::vector<double> coords(2 * count * hammer::samples);
    hammer::PathColumns paths{coords.data(), coords.data() + coords.size() / 2};
    for (std::size_t e = 0; e < count; ++e) {
      const double t = static_cast<double>(e) / count;
      hammer::initialize_path(paths, e,
                              {{0.1, 0.2 + 0.5 * t}, {0.9, 0.7 - 0.25 * t}});
    }
    // Vary the multiplicities and let subsequent rounds consume the deposits.
    hammer::evolve_paths(
        paths, count, 0, 3, threads, [](std::size_t e) { return 1 + e % 7; },
        [] {});
    return coords;
  };
  const auto serial = run(1);
  const auto parallel = run(3);
  return std::memcmp(serial.data(), parallel.data(),
                     serial.size() * sizeof(double)) == 0;
}

bool check_density_gradient() {
  namespace hammer = vizier::hammer;
  std::vector<double> density(hammer::cells);
  for (int i = 0; i < hammer::cells; ++i) {
    density[i] = (i % 37) * 1.25 + (i % 997) / 41.0;
  }
  std::vector<hammer::GradientCoefficients> field(hammer::cells);
  hammer::build_gradient_field(density.data(), field);
  std::vector<double> probes{-1.25, 0.125, 1.25, 27.875, 254.75, 256.25};
  for (int i = 0; i < hammer::grid_size; ++i) {
    const double v = i;
    probes.insert(probes.end(),
                  {std::nextafter(v, v - 1), v, std::nextafter(v, v + 1)});
  }
  for (double x : probes) {
    for (double y : probes) {
      const auto [gx, gy] = hammer::density_gradient(density.data(), x, y);
      const auto [cached_x, cached_y] =
          hammer::field_gradient(field.data(), density.data(), x, y);
      const bool interior = x >= 1 && y >= 1 && x < hammer::grid_size - 2 &&
                            y < hammer::grid_size - 2;
      const double tolerance = interior ? 1e-11 : 0.0;
      if (!(std::abs(cached_x - gx) <= tolerance &&
            std::abs(cached_y - gy) <= tolerance)) {
        return false;
      }
      if (gx != hammer::sample_density(density.data(), x + 1, y) -
                    hammer::sample_density(density.data(), x - 1, y) ||
          gy != hammer::sample_density(density.data(), x, y + 1) -
                    hammer::sample_density(density.data(), x, y - 1)) {
        return false;
      }
    }
  }
  return true;
}
} // namespace

int main() {
  if (!check_gaussian_blur() || !check_density_gradient() ||
      !check_group_index() || !check_grouped_initialization() ||
      !check_path_scheduling()) {
    return EXIT_FAILURE;
  }
  namespace hammer = vizier::hammer;
  const std::array<double, 6> x{1, 3, -2, -1, 3, 0}, y{1, 0, 1, -2, 0, -2};
  const std::array<int, 7> from{1, 2, 3, 4, 5, 1, 2}, to{4, 5, 4, 5, 6, 2, 6};
  const hammer::Layout layout{x.data(), y.data(), static_cast<int>(x.size())};
  const hammer::Edges edges{from.data(), to.data(), from.size()};
  const auto count = edges.size * hammer::samples;
  std::vector<double> sx(count), sy(count), px(count), py(count);
  hammer::route(layout, edges, {sx.data(), sy.data()}, 1, false, [] {});
  hammer::route(layout, edges, {px.data(), py.data()}, 3, false, [] {});
  if (sx != px || sy != py) {
    return EXIT_FAILURE;
  }
  for (std::size_t e = 0; e < edges.size; ++e) {
    const auto first = e * hammer::samples;
    const auto last = first + hammer::samples - 1;
    if (e == 1) {
      for (auto i = first; i <= last; ++i) {
        if (sx[i] != 3 || sy[i] != 0) {
          return EXIT_FAILURE;
        }
      }
    }
    if (std::abs(sx[first] - x[from[e] - 1]) > 1e-10 ||
        std::abs(sy[first] - y[from[e] - 1]) > 1e-10 ||
        std::abs(sx[last] - x[to[e] - 1]) > 1e-10 ||
        std::abs(sy[last] - y[to[e] - 1]) > 1e-10) {
      return EXIT_FAILURE;
    }
  }
  return EXIT_SUCCESS;
}
