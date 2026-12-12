#include "height_distribution.h"

namespace lidrmetrics {

double quantile_type7(const std::vector<double>& sorted, double probability) {
    const double rank = 1 + (sorted.size() - 1) * probability;
    const auto lower = static_cast<std::size_t>(rank);
    const double weight = rank - lower;
    const double left = sorted[lower - 1];
    if (weight == 0 || left == sorted[lower]) return left;
    return (1 - weight) * left + weight * sorted[lower];
}

double median_absolute_deviation(const std::vector<double>& sorted, double median) {
    // Deviations on either side of the median are sorted outward. Merge
    // only as far as the middle deviation, without a second sort or copy.
    const auto split = std::lower_bound(sorted.begin(), sorted.end(), median);
    auto left = std::make_reverse_iterator(split);
    auto right = split;
    double previous = 0;
    double current = 0;
    for (std::size_t j = 0; j <= sorted.size() / 2; ++j) {
        previous = current;
        if (right == sorted.end() ||
            (left != sorted.rend() && median - *left <= *right - median)) {
            current = median - *left++;
        } else {
            current = *right++ - median;
        }
    }
    return sorted.size() % 2 ? current
        : static_cast<double>((static_cast<long double>(previous) + current) / 2);
}

std::optional<std::array<double, 4>> lmoments(const std::vector<double>& sorted) {
    // Sample probability-weighted moments (Hosking, 1990). At zero-based
    // rank j, the weight for order k is choose(j,k) / choose(n-1,k).
    const auto n = sorted.size();
    const double scale = std::max(std::abs(sorted.front()), std::abs(sorted.back()));
    // Leave extreme magnitudes to the legacy implementation.
    if (scale < std::numeric_limits<double>::min() * 1000 ||
        scale > std::numeric_limits<double>::max() / (20.0 * n)) return std::nullopt;

    const long double d1 = n - 1;
    const long double d2 = n - 2;
    const long double d3 = n - 3;
    const long double w1 = 1 / d1;
    const long double w2 = w1 / d2;
    const long double w3 = w2 / d3;
    long double b0 = 0;
    long double b1 = 0;
    long double b2 = 0;
    long double b3 = 0;
    for (std::size_t index = 0; index < n; ++index) {
        const long double j = index;
        const long double x = sorted[index];
        const long double rank1 = j * w1;
        const long double rank2 = j * (j - 1) * w2;
        const long double rank3 = j * (j - 1) * (j - 2) * w3;
        b0 += x;
        b1 += x * rank1;
        b2 += x * rank2;
        b3 += x * rank3;
    }

    const std::array<double, 4> out{
        static_cast<double>(b0 / n),
        static_cast<double>((2 * b1 - b0) / n),
        static_cast<double>((6 * (b2 - b1) + b0) / n),
        static_cast<double>((20 * b3 - 30 * b2 + 12 * b1 - b0) / n)
    };
    // Ratios amplify differences in floating-point cancellation near zero.
    // Let Lmoments reproduce its rounding and special values in that case.
    if (std::min(std::abs(out[0]), std::abs(out[1])) <= 1e-3 * scale) return std::nullopt;
    return out;
}

} // namespace lidrmetrics
