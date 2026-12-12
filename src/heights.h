#ifndef LIDRMETRICS_HEIGHTS_H
#define LIDRMETRICS_HEIGHTS_H

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <limits>
#include <optional>
#include <type_traits>
#include <vector>

namespace lidrmetrics {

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

template <typename T>
std::optional<Basic> basic(const T* z, std::size_t size, double cutoff) {
    Basic out;
    out.minimum = std::numeric_limits<double>::infinity();
    out.maximum = -out.minimum;
    long double sum = 0;
    for (std::size_t j = 0; j < size; ++j) {
        if (!finite_input(z[j])) return std::nullopt;
        const double height = z[j];
        if (height <= cutoff) continue;
        ++out.count;
        out.minimum = std::min(out.minimum, height);
        out.maximum = std::max(out.maximum, height);
        sum += height;
    }
    if (out.count == 0) return out;
    if (!std::isfinite(static_cast<double>(sum))) return std::nullopt;

    const long double mean = sum / out.count;
    long double correction = 0;
    for (std::size_t j = 0; j < size; ++j) {
        if (z[j] > cutoff) correction += z[j] - mean;
    }
    out.mean = static_cast<double>(mean + correction / out.count);

    long double second = 0;
    long double third = 0;
    long double fourth = 0;
    for (std::size_t j = 0; j < size; ++j) {
        if (z[j] <= cutoff) continue;
        const double delta = z[j] - out.mean;
        const double square = delta * delta;
        second += square;
        third += square * delta;
        fourth += square * square;
    }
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

template <typename Height, typename Intensity>
std::optional<std::size_t> home(const Height* z, const Intensity* intensity,
                               std::size_t size, double cutoff) {
    std::vector<std::size_t> order;
    order.reserve(size);
    for (std::size_t j = 0; j < size; ++j) {
        if (!finite_input(z[j]) || !finite_input(intensity[j])) return std::nullopt;
        if (z[j] > cutoff) order.push_back(j);
    }
    if (order.empty()) return size;

    std::sort(order.begin(), order.end(), [&](std::size_t lhs, std::size_t rhs) {
        if (z[lhs] == z[rhs]) return lhs < rhs;
        return z[lhs] < z[rhs];
    });
    const auto valid_sum = [](long double sum) {
        if constexpr (std::is_integral_v<Intensity>) {
            constexpr auto limit = std::numeric_limits<Intensity>::max();
            return sum >= -limit && sum <= limit;
        }
        return std::isfinite(static_cast<double>(sum));
    };

    long double sum = 0;
    std::vector<double> ascending(order.size());
    for (std::size_t j = 0; j < order.size(); ++j) {
        sum += intensity[order[j]];
        if (!valid_sum(sum)) return std::nullopt;
        ascending[j] = static_cast<double>(sum);
    }

    sum = 0;
    std::size_t best = size;
    double best_delta = std::numeric_limits<double>::infinity();
    // Visit heights in descending order and each tied group in input order.
    for (std::size_t end = order.size(); end > 0;) {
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

} // namespace lidrmetrics

#endif
