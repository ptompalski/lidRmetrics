#include "texture.h"
#include "raster_grid.h"

#include <algorithm>
#include <array>
#include <cmath>
#include <limits>

namespace lidrmetrics {

std::optional<CanopyGrid> canopy_maxima(const double* x, const double* y, const double* z,
                                       std::size_t size, double resolution, double cutoff,
                                       bool allow_gaps) {
    int exponent;
    // Restrict this path to binary resolutions that give an exact grid span.
    if (size < 4 || std::frexp(resolution, &exponent) != 0.5 ||
        exponent < -20 || exponent > 20) return std::nullopt;

    constexpr double infinity = std::numeric_limits<double>::infinity();
    double xmin = infinity, xmax = -infinity, ymin = infinity, ymax = -infinity;
    std::size_t retained = 0;
    for (std::size_t i = 0; i < size; ++i) {
        if (!std::isfinite(x[i]) || !std::isfinite(y[i]) || !std::isfinite(z[i])) {
            return std::nullopt;
        }
        if (z[i] <= cutoff) continue;
        ++retained;
        xmin = std::min(xmin, x[i]);
        xmax = std::max(xmax, x[i]);
        ymin = std::min(ymin, y[i]);
        ymax = std::max(ymax, y[i]);
    }
    // Leave ample precision for the half-cell offset and edge calculations.
    const double limit = std::ldexp(resolution, 40);
    if (retained < 4 || xmin < -limit || xmax > limit || ymin < -limit || ymax > limit) {
        return std::nullopt;
    }

    const auto horizontal = aligned_raster_axis(xmin, xmax, resolution);
    const auto vertical = aligned_raster_axis(ymin, ymax, resolution);
    // Cap dense storage for sparse plots whose bounding grid exceeds the input size.
    const auto max_cells = allow_gaps ? std::max<std::size_t>(retained, 1000000) : retained;
    if (!horizontal || !vertical || horizontal->cells < 2 || vertical->cells < 2 ||
        static_cast<std::size_t>(horizontal->cells) > max_cells / vertical->cells) {
        return std::nullopt;
    }

    const auto cells = static_cast<std::size_t>(horizontal->cells) * vertical->cells;
    CanopyGrid grid{vertical->cells, horizontal->cells, horizontal->lower, vertical->upper,
                    std::vector<double>(cells, -infinity)};
    std::size_t empty = cells;
    for (std::size_t i = 0; i < size; ++i) {
        if (z[i] <= cutoff) continue;
        const double col = raster_column(x[i], *horizontal);
        const double row = raster_row(y[i], *vertical);
        if (!(col >= 0 && col < grid.columns && row >= 0 && row < grid.rows)) {
            return std::nullopt;
        }
        auto& height = grid.heights[static_cast<std::size_t>(row) * grid.columns +
                                    static_cast<std::size_t>(col)];
        if (height == -infinity) --empty;
        height = std::max(height, z[i]);
    }
    if (empty != 0 && !allow_gaps) return std::nullopt;
    return grid;
}

std::optional<Texture> default_texture(const int* levels, std::size_t size, std::size_t columns) {
    constexpr int grey_count = 32;
    if (columns == 0 || size <= columns || size % columns != 0) return std::nullopt;

    std::array<std::size_t, grey_count * grey_count> counts{};
    for (std::size_t i = columns; i < size; ++i) {
        const int first = levels[i - columns];
        const int second = levels[i];
        if (first < 1 || first > grey_count || second < 1 || second > grey_count) {
            return std::nullopt;
        }
        ++counts[(first - 1) * grey_count + second - 1];
        ++counts[(second - 1) * grey_count + first - 1];
    }

    // Use the normalized joint distribution, as in GLCMTextures (Alexander
    // Ilich, GPL-3). Symmetry gives the same mean and variance for both axes.
    const double pair_count = 2.0 * static_cast<double>(size - columns);
    Texture result;
    for (int j = 0; j < grey_count; ++j) {
        for (int i = 0; i < grey_count; ++i) {
            const auto count = counts[j * grey_count + i];
            if (count == 0) continue;
            const double probability = count / pair_count;
            const int difference = std::abs(i - j);
            const int squared = difference * difference;
            result.contrast += squared * probability;
            result.dissimilarity += difference * probability;
            result.homogeneity += probability / (1 + squared);
            result.asm_value += probability * probability;
            result.entropy -= probability * std::log(probability);
            result.mean += i * probability;
        }
    }
    double covariance = 0;
    for (int j = 0; j < grey_count; ++j) {
        for (int i = 0; i < grey_count; ++i) {
            const auto count = counts[j * grey_count + i];
            if (count == 0) continue;
            const double probability = count / pair_count;
            const double centered = i - result.mean;
            result.variance += centered * centered * probability;
            covariance += centered * (j - result.mean) * probability;
        }
    }
    result.correlation = covariance / result.variance;
    return result;
}

} // namespace lidrmetrics
