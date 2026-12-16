#ifndef LIDRMETRICS_VOXELS_H
#define LIDRMETRICS_VOXELS_H

#include <cstddef>
#include <optional>
#include <vector>

namespace lidrmetrics {

struct Voxel {
    double x;
    double y;
    double z;
};

struct VoxelCounts {
    long double total = 0;
    long double under_canopy = 0;
    long double open_gap = 0;
    long double closed_gap = 0;
    std::size_t euphotic = 0;
    std::size_t oligophotic = 0;
};

struct VerticalStructure {
    double rumple;
    double sd;
    double cv;
};

// Round XYZ to the voxel grid as lidR::round_any() does, keep rounded Z above
// the cutoff and return unique cells sorted lexicographically.
std::optional<std::vector<Voxel>> occupied_voxels(const double* x, const double* y,
                                                 const double* z, std::size_t size,
                                                 double vox_size, double cutoff);

// Reproduce R's seq(from, to, by = by) for finite doubles, or decline unsupported spans.
std::optional<std::vector<double>> regular_axis(double from, double to, double by);

// Count occupancy and adapted Lefsky classes using the union of regular axes and occupied cells.
VoxelCounts count_voxels(const std::vector<Voxel>& occupied,
                         const double* x, std::size_t nx, const double* y, std::size_t ny,
                         const double* z, std::size_t nz);

// Compute inverse Simpson diversity of occupied voxel counts per layer.
double effective_voxel_layers(const std::vector<Voxel>& occupied);

// Count rounded heights with the legacy right-closed histogram and boundary tolerance.
std::optional<std::vector<int>> voxel_histogram(const std::vector<Voxel>& occupied,
    const double* breaks, std::size_t size, double height_range);

// Compute the legacy voxel histogram summaries from counts and bin edges.
VerticalStructure vertical_structure(const int* counts, const double* breaks,
                                     std::size_t bins, double vox_size);

} // namespace lidrmetrics

#endif
