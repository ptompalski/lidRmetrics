#include "rumple.h"
#include "texture.h"
#include "voxels.h"

#include <cassert>
#include <cmath>
#include <limits>

int main() {
    const double xyz[] = {0, 1, 0, 3, 5, 3, 0, 0, 1, 0, 0, 2, 0, 0, 1, 0, 0, 0};
    const int triangles[] = {1, 4, 2, 5, 3, 6};
    const double score = lidrmetrics::rumple_area_ratio(triangles, 2, xyz, 6);
    assert(std::abs(score - (std::sqrt(2.) + 4) / 5) < 1e-15);
    assert(std::isnan(lidrmetrics::rumple_area_ratio(nullptr, 0, xyz, 6)));

    const double x[] = {0.1, 2.1, 0.1, 0.1};
    const double y[] = {0.1, 0.1, 2.1, 0.1};
    const double z[] = {3, 4, 5, 8};
    const double missing = -std::numeric_limits<double>::infinity();
    const auto canopy = lidrmetrics::canopy_maxima(x, y, z, 4, 1, missing, true);
    assert(canopy && canopy->rows == 3 && canopy->columns == 3);
    assert((canopy->heights == std::vector<double>{5, missing, missing, missing, missing,
                                                   missing, 8, missing, 4}));

    const double breaks[] = {0, 1, 2};
    const std::vector<lidrmetrics::Voxel> voxels{{0, 0, 0}, {0, 1, 1 + 1e-7},
                                                 {1, 0, 1 + 3e-7}, {1, 1, 2}};
    const auto counts = lidrmetrics::voxel_histogram(voxels, breaks, 3, 2);
    assert((counts && *counts == std::vector<int>{2, 2}));
}
