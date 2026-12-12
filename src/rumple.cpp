#include "rumple.h"

#include <algorithm>
#include <cmath>
#include <limits>
#include <unordered_map>

namespace lidrmetrics {
namespace {

struct Axis {
    double lower;
    double upper;
    int cells;
    double step;
};

std::optional<Axis> rumple_axis(double min, double max, double pixel_size) {
    // Follow lidR's grid layout (Jean-Romain Roussel, GPL-3). Keep the upper
    // bound multiplication rounded before adding the last cell width.
    const double half = 0.5 * pixel_size;
    const double lower = std::round((min - half) / pixel_size) * pixel_size;
    const volatile double last = std::round((max - half) / pixel_size) * pixel_size;
    const double upper = last + pixel_size;
    const double span = upper - lower;
    const double cells = std::nearbyint(span / pixel_size);
    if (!(cells >= 1 && cells <= std::numeric_limits<int>::max())) return std::nullopt;

    // lidR computes the effective resolution from the span and cell count.
    return Axis{lower, upper, static_cast<int>(cells), span / cells};
}

} // namespace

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

    const auto horizontal = rumple_axis(xmin, xmax, pixel_size);
    const auto vertical = rumple_axis(ymin, ymax, pixel_size);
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
        const double col = x[i] == horizontal->upper ? horizontal->cells - 1 :
            std::floor((x[i] - horizontal->lower) / horizontal->step);
        const double row = y[i] == vertical->lower ? vertical->cells - 1 :
            std::floor((vertical->upper - y[i]) / vertical->step);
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
