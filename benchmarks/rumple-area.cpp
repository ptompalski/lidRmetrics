#include <cmath>
#include <cstddef>
#include <stdexcept>

namespace {

// Use the cross-product area formulas from lidR's C_tinfo() (GPL-3).
// This accumulator visits triangles in the same order as R's column sums.
double area_ratio(const int* triangles, std::size_t count,
                  const double* xyz, int points) {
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
    // R casts each sum to double before computing the ratio.
    return static_cast<double>(area) / static_cast<double>(projected);
}

} // namespace

#include <Rcpp.h>

// [[Rcpp::plugins(cpp17)]]
// [[Rcpp::export(rng = false)]]
double rumple_area_ratio(Rcpp::IntegerMatrix triangles, Rcpp::NumericMatrix xyz) {
    if (triangles.ncol() != 3 || xyz.ncol() != 3 || xyz.nrow() < 3) {
        Rcpp::stop("Expected three triangle index columns and at least three XYZ points.");
    }
    // A zero-triangle mesh has two zero sums, matching the reference's NaN.
    if (triangles.nrow() == 0) return R_NaN;
    return area_ratio(triangles.begin(), triangles.nrow(), xyz.begin(), xyz.nrow());
}
