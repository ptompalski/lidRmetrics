#ifndef LIDRMETRICS_HEIGHTS_H
#define LIDRMETRICS_HEIGHTS_H

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <limits>
#include <optional>
#include <type_traits>
#include <utility>
#include <vector>

namespace lidrmetrics {

// R's integer NA uses the minimum integer. Doubles must be finite.
template <typename T>
bool finite_input(T value) {
    if constexpr (std::is_integral_v<T>) {
        return value != std::numeric_limits<T>::min();
    }
    return std::isfinite(value);
}

struct Basic {
    std::size_t count = 0;
    double minimum = 0;
    double maximum = 0;
    double mean = 0;
    double variance = 0;
    double skewness = 0;
    double kurtosis = 0;
};

// Borrow z and cache summaries for heights strictly above the cutoff.
// When height_order is supplied, sorted() emits zero-based retained indices.
template <typename T>
class Heights {
public:
    Heights(const T* z, std::size_t size, double cutoff, std::vector<int>* height_order = nullptr)
        : z_(z), size_(size), cutoff_(cutoff), height_order_(height_order) {
        for (std::size_t j = 0; j < size_; ++j) {
            if (!finite_input(z_[j])) {
                valid_ = false;
                return;
            }
            const double height = z_[j];
            if (height <= cutoff_) continue;
            ++count_;
            minimum_ = std::min(minimum_, height);
            maximum_ = std::max(maximum_, height);
            sum_ += height;
        }
    }

    // Check valid() before requesting summaries. Empty minima and maxima are sentinels.
    bool valid() const { return valid_; }
    std::size_t size() const { return count_; }
    double minimum() const { return minimum_; }
    double maximum() const { return maximum_; }

    // Visit the retained values or original indices in input order.
    template <typename Function>
    void for_each(Function visit) const {
        for_each_retained([&](std::size_t j) { visit(z_[j]); });
    }

    template <typename Function>
    void for_each_retained(Function visit) const {
        for (std::size_t j = 0; j < size_; ++j) {
            if (z_[j] > cutoff_) visit(j);
        }
    }

    // Use the corrected mean used for real vectors by base R.
    double mean() {
        if (mean_) return *mean_;
        if (!std::isfinite(static_cast<double>(sum_))) {
            return std::numeric_limits<double>::quiet_NaN();
        }
        long double center = sum_ / count_;
        if constexpr (!std::is_integral_v<T>) {
            long double correction = 0;
            for_each([&](T height) { correction += height - center; });
            center += correction / count_;
        }
        mean_ = static_cast<double>(center);
        return *mean_;
    }

    const std::vector<double>& sorted() {
        if (!sorted_) {
            sorted_.emplace();
            sorted_->reserve(count_);
            if (height_order_) {
                // HOME visits ties in input order, in both directions.
                std::vector<std::pair<T, int>> points;
                points.reserve(count_);
                for_each_retained([&](std::size_t j) {
                    points.emplace_back(z_[j], static_cast<int>(j));
                });
                std::sort(points.begin(), points.end());
                height_order_->reserve(count_);
                for (const auto& point : points) {
                    sorted_->push_back(point.first);
                    height_order_->push_back(point.second);
                }
            } else {
                for_each([&](T height) { sorted_->push_back(height); });
                std::sort(sorted_->begin(), sorted_->end());
            }
        }
        return *sorted_;
    }

    // Count heights strictly above level, using the cached sort if available.
    std::size_t count_above(double level) const {
        if (sorted_) {
            return sorted_->end() - std::upper_bound(sorted_->begin(), sorted_->end(), level);
        }
        std::size_t count = 0;
        for_each([&](T height) { count += height > level; });
        return count;
    }

private:
    const T* z_;
    std::size_t size_;
    double cutoff_;
    std::vector<int>* height_order_;
    bool valid_ = true;
    std::size_t count_ = 0;
    double minimum_ = std::numeric_limits<double>::infinity();
    double maximum_ = -std::numeric_limits<double>::infinity();
    long double sum_ = 0;
    std::optional<double> mean_;
    std::optional<std::vector<double>> sorted_;
};

// Central moments and sample variance for the retained heights.
template <typename T>
std::optional<Basic> basic(Heights<T>& heights) {
    Basic out;
    out.count = heights.size();
    if (out.count == 0) return out;
    out.minimum = heights.minimum();
    out.maximum = heights.maximum();
    out.mean = heights.mean();
    if (!std::isfinite(out.mean)) return std::nullopt;
    long double second = 0;
    long double third = 0;
    long double fourth = 0;
    heights.for_each([&](T height) {
        const double delta = height - out.mean;
        const double square = delta * delta;
        second += square;
        third += square * delta;
        fourth += square * square;
    });
    const double n = static_cast<double>(out.count);
    const double sum2 = static_cast<double>(second);
    const double sum3 = static_cast<double>(third);
    const double sum4 = static_cast<double>(fourth);
    const double kurtosis_denominator = sum2 * sum2;
    // At the limits of double precision, R's power and variance operations
    // can round differently. Preserve their special values through the fallback.
    if (!std::isfinite(sum3) || !std::isfinite(n * sum4) ||
        (out.minimum != out.maximum && !std::isnormal(kurtosis_denominator))) {
        return std::nullopt;
    }
    if (out.count > 1) out.variance = static_cast<double>(second / (out.count - 1));
    out.skewness = (sum3 / n) / std::pow(sum2 / n, 1.5);
    out.kurtosis = n * sum4 / kurtosis_denominator;
    return out;
}

// Compare inclusive intensity sums in both directions along an existing height order.
// Return size for an empty subset, or no result when R must handle the input.
template <typename Height, typename Intensity, typename Index>
std::optional<std::size_t> home_from_order(const Height* z, const Intensity* intensity,
    std::size_t size, const Index* order, std::size_t retained) {
    if (retained == 0) return size;
    const auto valid_sum = [](long double sum) {
        if constexpr (std::is_integral_v<Intensity>) {
            constexpr auto limit = std::numeric_limits<Intensity>::max();
            return sum >= -limit && sum <= limit;
        }
        return std::isfinite(static_cast<double>(sum));
    };

    long double sum = 0;
    std::vector<double> ascending(retained);
    for (std::size_t j = 0; j < retained; ++j) {
        if (!finite_input(intensity[order[j]])) return std::nullopt;
        sum += intensity[order[j]];
        if (!valid_sum(sum)) return std::nullopt;
        ascending[j] = static_cast<double>(sum);
    }

    sum = 0;
    std::size_t best = size;
    double best_delta = std::numeric_limits<double>::infinity();
    // Visit heights in descending order and each tied group in input order.
    for (std::size_t end = retained; end > 0;) {
        std::size_t begin = end - 1;
        while (begin > 0 && z[order[begin - 1]] == z[order[end - 1]]) --begin;
        for (std::size_t j = begin; j < end; ++j) {
            sum += intensity[order[j]];
            if (!valid_sum(sum)) return std::nullopt;
            const double delta = std::abs(ascending[j] - static_cast<double>(sum));
            if (!valid_sum(delta)) return std::nullopt;
            if (delta < best_delta) {
                best_delta = delta;
                best = order[j];
            }
        }
        end = begin;
    }
    if (best == size) return std::nullopt;
    return best;
}

// Construct a stable height order for standalone HOME before comparing the sums.
template <typename Height, typename Intensity>
std::optional<std::size_t> home(const Height* z, const Intensity* intensity,
                               std::size_t size, double cutoff) {
    // Sorting contiguous (height, index) pairs gives the same order as an
    // indirect height-then-index comparison, with better memory locality.
    std::vector<std::pair<Height, std::size_t>> points;
    points.reserve(size);
    for (std::size_t j = 0; j < size; ++j) {
        if (!finite_input(z[j]) || !finite_input(intensity[j])) return std::nullopt;
        if (z[j] > cutoff) points.emplace_back(z[j], j);
    }
    std::sort(points.begin(), points.end());
    std::vector<std::size_t> order(points.size());
    std::transform(points.begin(), points.end(), order.begin(),
                   [](const auto& point) { return point.second; });
    return home_from_order(z, intensity, size, order.data(), order.size());
}

} // namespace lidrmetrics

#endif
