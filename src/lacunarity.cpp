#include "lacunarity.h"
#include "box_grid.h"

#include <algorithm>
#include <limits>

namespace lidrmetrics {

std::vector<double> lacunarity(const double* x, const double* y, const double* z,
                               std::size_t point_count, double voxel_size, const int* sizes,
                               std::size_t scale_count, double cutoff,
                               const std::array<double, 3>& origin,
                               const std::optional<std::array<int, 3>>& dimensions) {
    std::vector<double> result(scale_count, std::numeric_limits<double>::quiet_NaN());
    using Voxel = std::array<std::int64_t, 3>;
    std::vector<Voxel> voxels;
    Voxel lower, upper;
    lower.fill(std::numeric_limits<std::int64_t>::max());
    upper.fill(std::numeric_limits<std::int64_t>::min());
    for (std::size_t i = 0; i < point_count; ++i) {
        if (z[i] <= cutoff) continue;
        const std::array<double, 3> index = {floor_grid_index(x[i], origin[0], voxel_size),
                                             floor_grid_index(y[i], origin[1], voxel_size),
                                             floor_grid_index(z[i], origin[2], voxel_size)};
        if (dimensions && (index[0] < 0 || index[0] >= (*dimensions)[0] ||
                           index[1] < 0 || index[1] >= (*dimensions)[1] ||
                           index[2] < 0 || index[2] >= (*dimensions)[2])) continue;
        const Voxel voxel = {checked_grid_index(index[0]), checked_grid_index(index[1]),
                             checked_grid_index(index[2])};
        if (!dimensions) {
            for (std::size_t axis = 0; axis < voxel.size(); ++axis) {
                lower[axis] = std::min(lower[axis], voxel[axis]);
                upper[axis] = std::max(upper[axis], voxel[axis]);
            }
        }
        voxels.push_back(voxel);
    }
    if (voxels.empty()) return result;

    Voxel extent;
    if (dimensions) {
        lower = {0, 0, 0};
        extent = {(*dimensions)[0], (*dimensions)[1], (*dimensions)[2]};
    } else {
        for (std::size_t axis = 0; axis < extent.size(); ++axis) {
            extent[axis] = upper[axis] - lower[axis] + 1;
        }
    }
    const auto min_extent = *std::min_element(extent.begin(), extent.end());
    if (*std::min_element(sizes, sizes + scale_count) > min_extent) return result;

    // A zero plane at the start of each axis simplifies boundary queries.
    // Bound the dense allocation and check the product before multiplying.
    constexpr std::size_t max_entries = 256u * 1024u * 1024u / sizeof(std::uint32_t);
    std::size_t entries = 1;
    for (auto length : extent) {
        if (static_cast<std::uint64_t>(length) + 1 > max_entries / entries) {
            throw std::length_error("Lacunarity grid is too large. Use coarser voxels or a smaller domain.");
        }
        entries *= static_cast<std::size_t>(length) + 1;
    }
    const auto nx = static_cast<std::size_t>(extent[0]);
    const auto ny = static_cast<std::size_t>(extent[1]);
    const auto nz = static_cast<std::size_t>(extent[2]);
    const auto row_stride = nx + 1;
    const auto plane_stride = row_stride * (ny + 1);
    std::vector<std::uint32_t> prefix(entries, 0);
    for (const auto& voxel : voxels) {
        const auto ix = static_cast<std::size_t>(voxel[0] - lower[0] + 1);
        const auto iy = static_cast<std::size_t>(voxel[1] - lower[1] + 1);
        const auto iz = static_cast<std::size_t>(voxel[2] - lower[2] + 1);
        prefix[iz * plane_stride + iy * row_stride + ix] = 1;
    }
    for (std::size_t iz = 1; iz <= nz; ++iz) {
        for (std::size_t iy = 1; iy <= ny; ++iy) {
            const auto row = iz * plane_stride + iy * row_stride;
            std::uint32_t row_mass = 0;
            for (std::size_t ix = 1; ix <= nx; ++ix) {
                const auto current = row + ix;
                const auto previous_row = current - row_stride;
                row_mass += prefix[current];
                const auto above_in_plane = prefix[previous_row] - prefix[previous_row - plane_stride];
                prefix[current] = prefix[current - plane_stride] + above_in_plane + row_mass;
            }
        }
    }

    for (std::size_t i = 0; i < scale_count; ++i) {
        if (sizes[i] > min_extent) continue;
        const auto width = static_cast<std::size_t>(sizes[i]);
        if (width == 1) {
            result[i] = static_cast<double>(nx * ny * nz) / prefix.back();
            continue;
        }
        const auto y_span = width * row_stride;
        const auto z_span = width * plane_stride;
        const auto rectangle_mass = [&](std::size_t corner) {
            const auto far_row = corner + y_span;
            return (prefix[far_row + width] - prefix[far_row]) -
                   (prefix[corner + width] - prefix[corner]);
        };
        double total_mass = 0;
        double squared_mass = 0;
        for (std::size_t iz = 0; iz <= nz - width; ++iz) {
            for (std::size_t iy = 0; iy <= ny - width; ++iy) {
                const auto row = iz * plane_stride + iy * row_stride;
                for (std::size_t ix = 0; ix <= nx - width; ++ix) {
                    const double mass = rectangle_mass(row + ix + z_span) - rectangle_mass(row + ix);
                    total_mass += mass;
                    squared_mass += mass * mass;
                }
            }
        }
        const auto windows = (nx - width + 1) * (ny - width + 1) * (nz - width + 1);
        result[i] = std::max(1.0, windows * squared_mass / (total_mass * total_mass));
    }
    return result;
}

} // namespace lidrmetrics
