#include "box_dimension.h"

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <stdexcept>

namespace lidrmetrics {
namespace {

std::int64_t box_index(double coordinate, double origin, double size) {
    const double index = std::floor((coordinate - origin) / size);
    // Beyond this range, a double cannot represent consecutive grid indices.
    constexpr double index_limit = 0x1p53;
    if (!(index > -index_limit && index < index_limit)) {
        throw std::range_error("Coordinates and box sizes must give representable box indices.");
    }
    return static_cast<std::int64_t>(index);
}

} // namespace

std::vector<double> box_counts(const double* x, const double* y, const double* z,
                               std::size_t point_count, const double* sizes,
                               std::size_t scale_count, const std::array<double, 3>& origin) {
    std::vector<double> counts(scale_count);
    std::vector<std::array<std::int64_t, 3>> boxes(point_count);
    for (std::size_t scale = 0; scale < scale_count; ++scale) {
        const double size = sizes[scale];
        for (std::size_t i = 0; i < point_count; ++i) {
            boxes[i] = {box_index(x[i], origin[0], size), box_index(y[i], origin[1], size),
                        box_index(z[i], origin[2], size)};
        }
        std::sort(boxes.begin(), boxes.end());
        const auto end = std::unique(boxes.begin(), boxes.end());
        counts[scale] = static_cast<double>(end - boxes.begin());
    }
    return counts;
}

} // namespace lidrmetrics
