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

    // Apply the LAS echo classes. Invalid records do not enter the denominator.
    template <typename Return, typename Total>
    bool add(Return rn, Total nr) {
        if (!finite_input(rn) || !finite_input(nr)) return false;
        const double number = rn;
        const double total = nr;
        if (number <= 0 || total <= 0 || number > total) return true;
        ++valid;
        first += number == 1;
        intermediate += number > 1 && number < total;
        last += number > 1 && number == total;
        single += total == 1;
        multiple += total > 1;
        return true;
    }
};

// Count all supplied pairs, signalling fallback if a pair is non-finite.
template <typename Return, typename Total>
std::optional<EchoCounts> count_echoes(const Return* returns, const Total* totals, std::size_t n) {
    EchoCounts counts;
    for (std::size_t j = 0; j < n; ++j) {
        if (!counts.add(returns[j], totals[j])) return std::nullopt;
    }
    return counts;
}

// LAS return numbers fit in four bits. Index by the actual encoded number,
// including zero so that invalid returns cannot shift other categories.
using ReturnCounts = std::array<int, 16>;

// Add a number to its LAS category, omitting missing values as R table() does.
template <typename T>
bool add_return_number(ReturnCounts& counts, T value) {
    if constexpr (std::is_integral_v<T>) {
        if (!finite_input(value)) return true; // table() omits NA
    } else {
        if (std::isnan(value)) return true;
    }
    if (value < 0 || value >= static_cast<T>(counts.size())) return false;
    const auto index = static_cast<std::size_t>(value);
    if (value != static_cast<T>(index)) return false;
    ++counts[index];
    return true;
}

// Return an indexed count table, or no result for categories outside the native range.
template <typename T>
std::optional<ReturnCounts> count_return_numbers(const T* returns, std::size_t n) {
    ReturnCounts counts{};
    for (std::size_t j = 0; j < n; ++j) {
        if (!add_return_number(counts, returns[j])) return std::nullopt;
    }
    return counts;
}

struct SetReturnCounts {
    EchoCounts echo;
    ReturnCounts numbers{};
};

// Compute both return summaries on the same retained indices for sets 2 and 3.
template <typename Height, typename Return, typename Total>
std::optional<SetReturnCounts> count_set_returns(const Heights<Height>& heights,
                                                const Return* returns, const Total* totals) {
    SetReturnCounts counts;
    bool valid = true;
    heights.for_each_retained([&](std::size_t j) {
        valid &= counts.echo.add(returns[j], totals[j]) &&
                 add_return_number(counts.numbers, returns[j]);
    });
    if (!valid) return std::nullopt;
    return counts;
}

} // namespace lidrmetrics

#endif
