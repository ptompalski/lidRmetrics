#ifndef LIDRMETRICS_RUMPLE_H
#define LIDRMETRICS_RUMPLE_H

#include <cstddef>
#include <optional>
#include <vector>

namespace lidrmetrics {

// Keep the first maximum Z in each lidR highest() cell. Return the zero-based
// indices in input order, or no result if the aligned grid is unusable.
std::optional<std::vector<int>> rumple_indices(const double* x, const double* y,
                                               const double* z, std::size_t size,
                                               double pixel_size);

// Score one-based triangle indices and XYZ coordinates, both column-major.
double rumple_area_ratio(const int* triangles, std::size_t count,
                         const double* xyz, int points);

} // namespace lidrmetrics

#endif
