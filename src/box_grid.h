#ifndef LIDRMETRICS_BOX_GRID_H
#define LIDRMETRICS_BOX_GRID_H

#include <cmath>
#include <cstdint>
#include <stdexcept>

namespace lidrmetrics {

inline double floor_grid_index(double coordinate, double origin, double size) {
    return std::floor((coordinate - origin) / size);
}

inline std::int64_t checked_grid_index(double index) {
    // Beyond this range, a double cannot represent consecutive grid indices.
    constexpr double index_limit = 0x1p53;
    if (!(index > -index_limit && index < index_limit)) {
        throw std::range_error("Coordinates and box sizes must give representable box indices.");
    }
    return static_cast<std::int64_t>(index);
}

} // namespace lidrmetrics

#endif
