#ifndef LIDRMETRICS_RASTER_GRID_H
#define LIDRMETRICS_RASTER_GRID_H

#include <cmath>
#include <limits>
#include <optional>

namespace lidrmetrics {

struct RasterAxis {
    double lower;
    double upper;
    int cells;
    double step;
};

inline std::optional<RasterAxis> aligned_raster_axis(double min, double max, double resolution) {
    // Follow lidR's layout (Jean-Romain Roussel, GPL-3). Keep the upper
    // bound multiplication rounded before adding the last cell width.
    const double half = 0.5 * resolution;
    const double lower = std::round((min - half) / resolution) * resolution;
    const volatile double last = std::round((max - half) / resolution) * resolution;
    const double upper = last + resolution;
    const double span = upper - lower;
    const double cells = std::nearbyint(span / resolution);
    if (!(cells >= 1 && cells <= std::numeric_limits<int>::max())) return std::nullopt;

    return RasterAxis{lower, upper, static_cast<int>(cells), span / cells};
}

inline double raster_column(double x, const RasterAxis& axis) {
    return x == axis.upper ? axis.cells - 1 : std::floor((x - axis.lower) / axis.step);
}

inline double raster_row(double y, const RasterAxis& axis) {
    return y == axis.lower ? axis.cells - 1 : std::floor((axis.upper - y) / axis.step);
}

} // namespace lidrmetrics

#endif
