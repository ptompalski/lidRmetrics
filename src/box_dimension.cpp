#include "box_dimension.h"
#include "box_grid.h"

#include <algorithm>

namespace lidrmetrics {
namespace {

std::int64_t box_index(double coordinate, double origin, double size) {
    return checked_grid_index(floor_grid_index(coordinate, origin, size));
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
