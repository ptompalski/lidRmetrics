#include "rumple.h"
#include "raster_grid.h"

#include <algorithm>
#include <cmath>
#include <limits>
#include <unordered_map>

namespace lidrmetrics {

std::optional<std::vector<int>> rumple_indices(const double* x, const double* y,
                                               const double* z, std::size_t size,
                                               double pixel_size) {
    if (size == 0 || size > std::numeric_limits<int>::max() ||
        !std::isfinite(pixel_size) || pixel_size <= 0) return std::nullopt;

    double xmin = x[0], xmax = x[0];
    double ymin = y[0], ymax = y[0];
    for (std::size_t i = 0; i < size; ++i) {
        if (!std::isfinite(x[i]) || !std::isfinite(y[i]) || !std::isfinite(z[i])) {
            return std::nullopt;
        }
        xmin = std::min(xmin, x[i]);
        xmax = std::max(xmax, x[i]);
        ymin = std::min(ymin, y[i]);
        ymax = std::max(ymax, y[i]);
    }

    const auto horizontal = aligned_raster_axis(xmin, xmax, pixel_size);
    const auto vertical = aligned_raster_axis(ymin, ymax, pixel_size);
    if (!horizontal || !vertical ||
        horizontal->cells > std::numeric_limits<int>::max() / vertical->cells) {
        return std::nullopt;
    }

    const int cells = horizontal->cells * vertical->cells;
    const bool compact = static_cast<std::size_t>(cells) <= size;
    constexpr int unoccupied = -1;
    std::vector<int> selected(compact ? cells : 0, unoccupied);
    std::unordered_map<int, int> occupied;

    for (std::size_t i = 0; i < size; ++i) {
        // Cells are indexed east from the left edge and south from the top.
        // The right and bottom outer edges are included in the end cells.
        const double col = raster_column(x[i], *horizontal);
        const double row = raster_row(y[i], *vertical);
        if (!(col >= 0 && col < horizontal->cells && row >= 0 && row < vertical->cells)) {
            return std::nullopt;
        }

        const int cell = static_cast<int>(row) * horizontal->cells + static_cast<int>(col);
        int& winner = compact ? selected[cell] : occupied.try_emplace(cell, unoccupied).first->second;
        if (winner == unoccupied || z[i] > z[winner]) winner = static_cast<int>(i);
    }

    if (compact) {
        selected.erase(std::remove(selected.begin(), selected.end(), unoccupied), selected.end());
    } else {
        selected.reserve(occupied.size());
        for (const auto& cell : occupied) selected.push_back(cell.second);
    }
    // lidR applies a logical filter in input order, including for ties in Qhull.
    std::sort(selected.begin(), selected.end());
    return selected;
}

} // namespace lidrmetrics
