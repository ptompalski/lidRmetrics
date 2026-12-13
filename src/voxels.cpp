#include "voxels.h"
#include "vertical_profile.h"

#include <algorithm>
#include <cmath>
#include <limits>
#include <tuple>

namespace lidrmetrics {

namespace {

auto coordinates(const Voxel& voxel) {
    return std::tie(voxel.x, voxel.y, voxel.z);
}

bool same_column(const Voxel& a, const Voxel& b) {
    return a.x == b.x && a.y == b.y;
}

} // namespace

std::optional<std::vector<Voxel>> occupied_voxels(const double* x, const double* y,
                                                 const double* z, std::size_t size,
                                                 double cutoff) {
    std::vector<Voxel> occupied;
    occupied.reserve(size);
    for (std::size_t j = 0; j < size; ++j) {
        if (!std::isfinite(x[j]) || !std::isfinite(y[j]) || !std::isfinite(z[j])) {
            return std::nullopt;
        }
        if (z[j] > cutoff) occupied.push_back({x[j], y[j], z[j]});
    }
    std::sort(occupied.begin(), occupied.end(), [](const Voxel& a, const Voxel& b) {
        return coordinates(a) < coordinates(b);
    });
    occupied.erase(std::unique(occupied.begin(), occupied.end(), [](const Voxel& a, const Voxel& b) {
        return coordinates(a) == coordinates(b);
    }), occupied.end());
    return occupied;
}

VoxelCounts count_voxels(const std::vector<Voxel>& occupied,
                         const double* x, std::size_t nx, const double* y, std::size_t ny,
                         const double* z, std::size_t nz) {
    VoxelCounts counts;
    // Widen before multiplying the axis lengths to avoid integer overflow.
    counts.total = static_cast<long double>(nx) * ny * nz;
    for (auto first = occupied.begin(); first != occupied.end();) {
        auto end = std::find_if_not(first + 1, occupied.end(), [&](const Voxel& voxel) {
            return same_column(*first, voxel);
        });
        const double top = (end - 1)->z;
        const bool grid_column = std::binary_search(x, x + nx, first->x) &&
                                 std::binary_search(y, y + ny, first->y);
        const std::size_t grid_below = grid_column ? std::upper_bound(z, z + nz, top) - z : 0;
        std::size_t on_grid = 0;
        for (auto voxel = first; voxel != end; ++voxel) {
            if (grid_column && std::binary_search(z, z + grid_below, voxel->z)) ++on_grid;
            if (voxel->z >= 0.65 * top) {
                ++counts.euphotic;
            } else {
                ++counts.oligophotic;
            }
        }

        // The legacy outer join keeps occupied coordinates that do not occur
        // on the seq() grid, including differences from floating-point rounding.
        const std::size_t off_grid = (end - first) - on_grid;
        counts.total += off_grid;
        counts.under_canopy += static_cast<long double>(grid_below) + off_grid;
        if (grid_column) counts.open_gap += nz - grid_below;
        counts.closed_gap += grid_below - on_grid;
        first = end;
    }
    return counts;
}

std::optional<std::vector<int>> voxel_histogram(const std::vector<Voxel>& occupied,
    const double* breaks, std::size_t size, double height_range) {
    if (occupied.size() > std::numeric_limits<int>::max()) return std::nullopt;
    const auto edges = histogram_breaks(breaks, size, height_range, true, true);
    if (!edges) return std::nullopt;
    HeightBins bins(edges->data(), edges->size(), true, true);
    for (const auto& voxel : occupied) {
        if (!bins.add(voxel.z)) return std::nullopt;
    }
    return std::vector<int>(bins.counts().begin(), bins.counts().end());
}

VerticalStructure vertical_structure(const int* counts, const double* breaks,
                                     std::size_t bins, double vox_size) {
    const auto bounds = std::minmax_element(counts, counts + bins);
    const auto lowest = *bounds.first;
    const auto span = *bounds.second - lowest;
    const double nan = std::numeric_limits<double>::quiet_NaN();
    if (span == 0) return {nan, nan, nan};

    const auto normalized = [&](std::size_t j) {
        return static_cast<double>(counts[j] - lowest) / span;
    };
    long double sum = 0;
    long double distance = 0;
    for (std::size_t j = 0; j < bins; ++j) {
        const double freq = normalized(j);
        const double difference = freq - breaks[j];
        sum += freq;
        distance += difference * difference;
    }
    const long double mean = sum / bins;
    long double variation = 0;
    for (std::size_t j = 0; j < bins; ++j) {
        const double delta = normalized(j) - static_cast<double>(mean);
        variation += delta * delta;
    }
    const double sd = std::sqrt(static_cast<double>(variation / (bins - 1)));
    const double rumple = std::sqrt(static_cast<double>(distance)) / (bins * vox_size);
    return {rumple, sd, sd / static_cast<double>(mean) * 100};
}

} // namespace lidrmetrics
