#ifndef LIDRMETRICS_LACUNARITY_H
#define LIDRMETRICS_LACUNARITY_H

#include <array>
#include <cstddef>
#include <optional>
#include <vector>

namespace lidrmetrics {

std::vector<double> lacunarity(const double* x, const double* y, const double* z,
                               std::size_t point_count, double voxel_size, const int* sizes,
                               std::size_t scale_count, double cutoff,
                               const std::array<double, 3>& origin,
                               const std::optional<std::array<int, 3>>& dimensions);

} // namespace lidrmetrics

#endif
