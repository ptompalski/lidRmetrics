#include "vertical_profile.h"
#include <numeric>

namespace lidrmetrics {

bool HeightBins::add(double height) {
    if (height < *first_ || height > *last_) return false;
    if (right_closed_) {
        if (!include_lowest_ && height == *first_) return false;
        ++counts_[std::lower_bound(first_ + 1, last_, height) - first_ - 1];
    } else {
        if (!include_lowest_ && height == *last_) return false;
        ++counts_[std::upper_bound(first_ + 1, last_, height) - first_ - 1];
    }
    return true;
}

bool HeightBins::add_sorted(Iterator first, Iterator last) {
    if (first == last) return true;
    if (*first < *first_ || *(last - 1) > *last_) return false;
    if (!include_lowest_ &&
        (right_closed_ ? *first == *first_ : *(last - 1) == *last_)) return false;

    for (std::size_t bin = 0; bin + 1 < counts_.size(); ++bin) {
        const double edge = first_[bin + 1];
        const auto end = right_closed_ ? std::upper_bound(first, last, edge)
                                       : std::lower_bound(first, last, edge);
        counts_[bin] += end - first;
        first = end;
    }
    counts_.back() += last - first;
    return true;
}

std::optional<std::vector<double>> histogram_breaks(const double* breaks, std::size_t size,
    double range, bool right_closed, bool include_lowest) {
    double scale = range;
    if (size > 3) {
        std::vector<double> widths;
        widths.reserve(size - 1);
        for (std::size_t j = 1; j < size; ++j) widths.push_back(breaks[j] - breaks[j - 1]);
        if (size <= 5) {
            scale = *std::min_element(widths.begin(), widths.end());
        } else {
            std::sort(widths.begin(), widths.end());
            const auto middle = widths.size() / 2;
            scale = widths[middle];
            if (widths.size() % 2 == 0 && std::isfinite(scale)) {
                scale = static_cast<double>((static_cast<long double>(scale) + widths[middle - 1]) / 2);
            }
        }
    }
    const double fuzz = 1e-7 * scale;
    if (!std::isfinite(fuzz)) return std::nullopt;
    std::vector<double> edges(breaks, breaks + size);
    const double shift = right_closed ? fuzz : -fuzz;
    for (double& edge : edges) edge += shift;
    if (include_lowest) {
        if (right_closed) edges.front() = breaks[0] - fuzz;
        else edges.back() = breaks[size - 1] + fuzz;
    }
    return edges;
}

double normalized_entropy(const std::vector<std::size_t>& counts) {
    const auto total = std::accumulate(counts.begin(), counts.end(), std::size_t{0});
    if (total == 0) return std::numeric_limits<double>::quiet_NaN();
    long double entropy = 0;
    for (const auto count : counts) {
        if (count == 0) continue;
        const double p = static_cast<double>(count) / total;
        entropy -= p * std::log(p);
    }
    return static_cast<double>(entropy) / std::log(static_cast<double>(counts.size()));
}

std::optional<LadSummary> summarize_lad(const std::vector<std::size_t>& counts, double extinction) {
    std::vector<double> lad;
    lad.reserve(counts.size() - 1);
    auto below = counts.front();
    long double sum = 0;
    for (std::size_t j = 1; j < counts.size(); ++j) {
        const auto through_layer = below + counts[j];
        // A zero gap fraction becomes NA in lidR, including an empty prefix.
        if (below) {
            const double gap = static_cast<double>(below) / through_layer;
            const double density = -std::log(gap) / extinction;
            if (std::isfinite(density)) {
                lad.push_back(density);
                sum += density;
            }
        }
        below = through_layer;
    }
    // Let the R path emit its min/max warnings for an all-missing profile.
    if (lad.empty()) return std::nullopt;
    if (!std::isfinite(static_cast<double>(sum))) return std::nullopt;
    const auto bounds = std::minmax_element(lad.begin(), lad.end());
    const long double center = sum / lad.size();
    const double mean = static_cast<double>(center);
    LadSummary summary{*bounds.first, *bounds.second, mean, std::nullopt, static_cast<double>(sum)};
    if (lad.size() > 1) {
        long double squares = 0;
        for (const double density : lad) {
            const long double delta = density - center;
            squares += delta * delta;
        }
        const double variance = static_cast<double>(squares / (lad.size() - 1));
        summary.cv = std::sqrt(variance) / mean;
    }
    return summary;
}

} // namespace lidrmetrics
