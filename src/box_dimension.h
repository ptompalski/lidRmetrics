#ifndef LIDRMETRICS_BOX_DIMENSION_H
#define LIDRMETRICS_BOX_DIMENSION_H

#include <array>
#include <cstddef>
#include <vector>

namespace lidrmetrics {

std::vector<double> box_counts(const double* x, const double* y, const double* z,
                               std::size_t point_count, const double* sizes,
                               std::size_t scale_count, const std::array<double, 3>& origin);

} // namespace lidrmetrics

#endif
