#include "voxels.h"
#include "vertical_profile.h"

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <limits>
#include <tuple>
#include <unordered_map>

namespace lidrmetrics {

namespace {

auto coordinates(const Voxel& voxel) {
    return std::tie(voxel.x, voxel.y, voxel.z);
}

bool same_column(const Voxel& a, const Voxel& b) {
    return a.x == b.x && a.y == b.y;
}

} // namespace

namespace {

// Keys up to 2^50 keep key * vox_size exactly ordered and distinct, so integer
// keys reproduce the lexicographic order of the rounded coordinates.
constexpr double exact_key_limit = 1125899906842624.0;

struct Key {
    double x;
    double y;
    double z;
};

unsigned bits_for(std::uint64_t span) {
    unsigned bits = 0;
    while (span > 0) {
        ++bits;
        span >>= 1;
    }
    return bits;
}

} // namespace

std::optional<std::vector<Voxel>> occupied_voxels(const double* x, const double* y,
                                                 const double* z, std::size_t size,
                                                 double vox_size, double cutoff) {
    // Match lidR::round_any(): round(value / accuracy) * accuracy.
    std::vector<Key> keys;
    keys.reserve(size);
    double low[3] = {INFINITY, INFINITY, INFINITY};
    double high[3] = {-INFINITY, -INFINITY, -INFINITY};
    for (std::size_t j = 0; j < size; ++j) {
        const Key key{std::round(x[j] / vox_size), std::round(y[j] / vox_size),
                      std::round(z[j] / vox_size)};
        if (!std::isfinite(key.x * vox_size) || !std::isfinite(key.y * vox_size) ||
            !std::isfinite(key.z * vox_size)) {
            return std::nullopt;
        }
        if (!(key.z * vox_size > cutoff)) continue;
        keys.push_back(key);
        const double values[3] = {key.x, key.y, key.z};
        for (int axis = 0; axis < 3; ++axis) {
            low[axis] = std::min(low[axis], values[axis]);
            high[axis] = std::max(high[axis], values[axis]);
        }
    }

    std::vector<Voxel> occupied;
    if (keys.empty()) return occupied;
    const auto emit = [&](double kx, double ky, double kz) {
        occupied.push_back({kx * vox_size, ky * vox_size, kz * vox_size});
    };
    bool exact = true;
    for (int axis = 0; axis < 3; ++axis) {
        exact &= std::abs(low[axis]) <= exact_key_limit && std::abs(high[axis]) <= exact_key_limit;
    }
    if (exact) {
        const std::uint64_t span[3] = {
            static_cast<std::uint64_t>(high[0] - low[0]) + 1,
            static_cast<std::uint64_t>(high[1] - low[1]) + 1,
            static_cast<std::uint64_t>(high[2] - low[2]) + 1};
        const auto offset = [&](const Key& key, int axis) {
            const double value = axis == 0 ? key.x : axis == 1 ? key.y : key.z;
            return static_cast<std::uint64_t>(value - low[axis]);
        };
        const long double cells = static_cast<long double>(span[0]) * span[1] * span[2];
        if (cells <= std::max<long double>(8.0L * keys.size(), 65536.0L)) {
            // Mark a dense occupancy grid and read it back in x, y, z order.
            std::vector<unsigned char> filled(static_cast<std::size_t>(cells), 0);
            for (const auto& key : keys) {
                filled[(offset(key, 0) * span[1] + offset(key, 1)) * span[2] + offset(key, 2)] = 1;
            }
            std::size_t index = 0;
            for (std::uint64_t i = 0; i < span[0]; ++i) {
                for (std::uint64_t j = 0; j < span[1]; ++j) {
                    for (std::uint64_t k = 0; k < span[2]; ++k, ++index) {
                        if (filled[index]) {
                            emit(low[0] + static_cast<double>(i), low[1] + static_cast<double>(j),
                                 low[2] + static_cast<double>(k));
                        }
                    }
                }
            }
            return occupied;
        }
        const unsigned bits_y = bits_for(span[1] - 1);
        const unsigned bits_z = bits_for(span[2] - 1);
        if (bits_for(span[0] - 1) + bits_y + bits_z <= 64) {
            // Sort packed offsets when the occupied region is sparse.
            std::vector<std::uint64_t> packed;
            packed.reserve(keys.size());
            for (const auto& key : keys) {
                packed.push_back((offset(key, 0) << bits_y << bits_z) |
                                 (offset(key, 1) << bits_z) | offset(key, 2));
            }
            std::sort(packed.begin(), packed.end());
            packed.erase(std::unique(packed.begin(), packed.end()), packed.end());
            const std::uint64_t mask_z = bits_z ? (~std::uint64_t{0} >> (64 - bits_z)) : 0;
            const std::uint64_t mask_y = bits_y ? (~std::uint64_t{0} >> (64 - bits_y)) : 0;
            occupied.reserve(packed.size());
            for (const auto value : packed) {
                emit(low[0] + static_cast<double>(value >> bits_y >> bits_z),
                     low[1] + static_cast<double>((value >> bits_z) & mask_y),
                     low[2] + static_cast<double>(value & mask_z));
            }
            return occupied;
        }
    }

    occupied.reserve(keys.size());
    for (const auto& key : keys) emit(key.x, key.y, key.z);
    std::sort(occupied.begin(), occupied.end(), [](const Voxel& a, const Voxel& b) {
        return coordinates(a) < coordinates(b);
    });
    occupied.erase(std::unique(occupied.begin(), occupied.end(), [](const Voxel& a, const Voxel& b) {
        return coordinates(a) == coordinates(b);
    }), occupied.end());
    return occupied;
}

std::optional<std::vector<double>> regular_axis(double from, double to, double by) {
    // Follow seq.default(from, to, by = by) for finite doubles with from <= to and by > 0.
    const double del = to - from;
    if (del == 0 && to == 0) return std::vector<double>{to};
    const double n = del / by;
    if (!std::isfinite(del) || !std::isfinite(n) || n < 0 ||
        n > std::numeric_limits<int>::max()) {
        return std::nullopt;
    }
    if (std::abs(del) / std::max(std::abs(to), std::abs(from)) <
        100 * std::numeric_limits<double>::epsilon()) {
        return std::vector<double>{from};
    }
    const double steps = std::trunc(n + 1e-10);
    if (steps > std::numeric_limits<int>::max()) return std::nullopt;
    std::vector<double> axis(static_cast<std::size_t>(steps) + 1);
    for (std::size_t j = 0; j < axis.size(); ++j) {
        // Round j * by before adding, as seq() does. The volatile stops
        // compilers from contracting the multiply and add into one FMA.
        const volatile double step = static_cast<double>(j) * by;
        axis[j] = std::min(from + step, to);
    }
    return axis;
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

double effective_voxel_layers(const std::vector<Voxel>& occupied) {
    std::unordered_map<double, std::size_t> layers;
    for (const auto& voxel : occupied) {
        ++layers[voxel.z];
    }
    long double squared_mass = 0;
    for (const auto& layer : layers) {
        squared_mass += static_cast<long double>(layer.second) * layer.second;
    }
    const long double total = occupied.size();
    return static_cast<double>(total * total / squared_mass);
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
