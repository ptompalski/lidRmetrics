#include "rumple.h"
#include "raster_grid.h"

#include <algorithm>
#include <cmath>
#include <limits>
#include <stdexcept>
#include <unordered_map>

namespace lidrmetrics {

double rumple_area_ratio(const int* triangles, std::size_t count,
                         const double* xyz, int points) {
    if (count == 0) return std::numeric_limits<double>::quiet_NaN();

    // Cross-product areas from lidR's C_tinfo() (Jean-Romain Roussel, GPL-3).
    const double* x = xyz;
    const double* y = x + points;
    const double* z = y + points;
    const int* first = triangles;
    const int* second = first + count;
    const int* third = second + count;
    long double area = 0;
    long double projected = 0;

    for (std::size_t i = 0; i < count; ++i) {
        int a = first[i], b = second[i], c = third[i];
        if (a < 1 || a > points || b < 1 || b > points || c < 1 || c > points) {
            throw std::out_of_range("Triangle vertex index lies outside the coordinate matrix.");
        }
        --a;
        --b;
        --c;
        const double ux = x[a] - x[b], uy = y[a] - y[b], uz = z[a] - z[b];
        const double vx = x[a] - x[c], vy = y[a] - y[c], vz = z[a] - z[c];
        const double nx = uy * vz - uz * vy;
        const double ny = uz * vx - ux * vz;
        const double nz = ux * vy - uy * vx;
        area += 0.5 * std::sqrt(nx * nx + ny * ny + nz * nz);
        projected += 0.5 * std::abs(nz);
    }
    // Match R's sum() by casting each triangle-ordered sum before division.
    return static_cast<double>(area) / static_cast<double>(projected);
}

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
