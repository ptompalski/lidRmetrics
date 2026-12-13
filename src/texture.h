#ifndef LIDRMETRICS_TEXTURE_H
#define LIDRMETRICS_TEXTURE_H

#include <cstddef>
#include <optional>
#include <vector>

namespace lidrmetrics {

struct CanopyGrid {
    int rows;
    int columns;
    std::vector<double> heights;
};

// Return row-major cell maxima for a complete lidR p2r grid after the height cutoff.
// Defer unsupported layouts and empty cells to lidR rasterization and interpolation.
std::optional<CanopyGrid> complete_canopy(const double* x, const double* y, const double* z,
                                          std::size_t size, double resolution, double cutoff);

struct Texture {
    double contrast = 0;
    double dissimilarity = 0;
    double homogeneity = 0;
    double asm_value = 0;
    double entropy = 0;
    double mean = 0;
    double variance = 0;
    double correlation = 0;
};

// Row-major raster of one-based grey levels. The ForestTools default uses
// 32 levels and symmetric pairs between vertically adjacent cells.
// See ForestTools glcm() and the GLCMTextures joint distribution formulas.
std::optional<Texture> default_texture(const int* levels, std::size_t size, std::size_t columns);

} // namespace lidrmetrics

#endif
