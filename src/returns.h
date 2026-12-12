#ifndef LIDRMETRICS_RETURNS_H
#define LIDRMETRICS_RETURNS_H

#include "heights.h"
#include <array>

namespace lidrmetrics {

struct EchoCounts {
    int first = 0;
    int intermediate = 0;
    int last = 0;
    int single = 0;
    int multiple = 0;
    int valid = 0;
};

template <typename Return, typename Total>
std::optional<EchoCounts> count_echoes(const Return* returns, const Total* totals, std::size_t n) {
    EchoCounts counts;
    for (std::size_t j = 0; j < n; ++j) {
        const double number = returns[j];
        const double total = totals[j];
        if (!finite_input(returns[j]) || !finite_input(totals[j])) return std::nullopt;
        if (number <= 0 || total <= 0 || number > total) continue;
        ++counts.valid;
        counts.first += number == 1;
        counts.intermediate += number > 1 && number < total;
        counts.last += number > 1 && number == total;
        counts.single += total == 1;
        counts.multiple += total > 1;
    }
    return counts;
}

// LAS return numbers fit in four bits. Index by the actual encoded number,
// including zero so that invalid returns cannot shift other categories.
using ReturnCounts = std::array<int, 16>;

template <typename T>
std::optional<ReturnCounts> count_return_numbers(const T* returns, std::size_t n) {
    ReturnCounts counts{};
    for (std::size_t j = 0; j < n; ++j) {
        const T value = returns[j];
        if constexpr (std::is_integral_v<T>) {
            if (!finite_input(value)) continue; // table() omits NA
        } else {
            if (std::isnan(value)) continue;
        }
        if (value < 0 || value >= static_cast<T>(counts.size())) return std::nullopt;
        const auto index = static_cast<std::size_t>(value);
        if (value != static_cast<T>(index)) return std::nullopt;
        ++counts[index];
    }
    return counts;
}

} // namespace lidrmetrics

#endif
