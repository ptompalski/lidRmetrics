#ifndef LIDRMETRICS_HEIGHT_DISTRIBUTION_H
#define LIDRMETRICS_HEIGHT_DISTRIBUTION_H

#include <array>
#include "heights.h"

namespace lidrmetrics {

// Interpolate a nonempty sorted sample at an R stats::quantile type-7 probability.
double quantile_type7(const std::vector<double>& sorted, double probability);

struct Dispersion {
    double iqr;
    double mean_deviation;
    double median_deviation;
    double relief_ratio;
};

// Median of absolute deviations from median, without stats::mad's scale factor.
double median_absolute_deviation(const std::vector<double>& sorted, double median);

// Summarize a nonempty height subset. Signal R fallback when arithmetic is unsafe.
template <typename T>
std::optional<Dispersion> dispersion(Heights<T>& heights) {
    const double center = heights.mean();
    const double range = heights.maximum() - heights.minimum();
    if (!std::isfinite(center) || !std::isfinite(range)) return std::nullopt;
    if constexpr (std::is_integral_v<T>) {
        // R subtracts the endpoints as integers when calculating relief.
        if (range > std::numeric_limits<T>::max()) return std::nullopt;
    }

    const auto& sorted = heights.sorted();
    const auto middle = sorted.size() / 2;
    const bool odd = sorted.size() % 2;
    const double median = odd ? sorted[middle]
        : static_cast<double>((static_cast<long double>(sorted[middle - 1]) + sorted[middle]) / 2);
    long double sum = 0;
    heights.for_each([&](T height) { sum += std::abs(height - center); });
    if (!std::isfinite(static_cast<double>(sum))) return std::nullopt;
    const double iqr = quantile_type7(sorted, 0.75) - quantile_type7(sorted, 0.25);
    return Dispersion{iqr, static_cast<double>(sum / sorted.size()),
                      median_absolute_deviation(sorted, median),
                      (center - heights.minimum()) / range};
}

// Hosking's first four sample L-moments for at least four sorted heights.
std::optional<std::array<double, 4>> lmoments(const std::vector<double>& sorted);

// Count cumulative percentages for Woods-style bins, excluding minimum heights.
template <typename T>
std::vector<double> canopy_density(Heights<T>& heights, std::size_t intervals,
                                   const double* breaks, std::size_t nbreaks, bool shared) {
    std::vector<std::size_t> counts(intervals);
    const auto end_bin = std::min(intervals, nbreaks);
    if (shared) {
        const auto& sorted = heights.sorted();
        auto begin = std::upper_bound(sorted.begin(), sorted.end(), heights.minimum());
        for (std::size_t bin = 0; bin < end_bin; ++bin) {
            const auto end = bin + 1 < nbreaks
                ? std::lower_bound(begin, sorted.end(), breaks[bin + 1]) : sorted.end();
            counts[bin] = end - begin;
            begin = end;
        }
    } else {
        heights.for_each([&](T height) {
            if (height <= heights.minimum()) return;
            const auto bin = std::upper_bound(breaks, breaks + nbreaks, height) - breaks;
            if (static_cast<std::size_t>(bin) <= intervals) ++counts[bin - 1];
        });
    }
    std::size_t total = 0;
    for (const auto count : counts) total += count;
    std::vector<double> out(intervals - 1);
    long double cumulative = 0;
    for (std::size_t j = 0; j < out.size(); ++j) {
        const double percent = static_cast<double>(counts[j]) / static_cast<double>(total) * 100;
        cumulative += percent;
        out[j] = static_cast<double>(cumulative);
    }
    return out;
}

} // namespace lidrmetrics

#endif
