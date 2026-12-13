#ifndef LIDRMETRICS_VERTICAL_PROFILE_H
#define LIDRMETRICS_VERTICAL_PROFILE_H

#include "heights.h"

namespace lidrmetrics {

// Borrow ascending breaks and count scalar heights or a sorted height range.
// Supports R hist() endpoint and closure conventions.
class HeightBins {
public:
    using Iterator = std::vector<double>::const_iterator;

    HeightBins(const double* breaks, std::size_t size, bool right_closed, bool include_lowest)
        : first_(breaks), last_(breaks + size - 1), right_closed_(right_closed),
          include_lowest_(include_lowest), counts_(size - 1) {}

    bool add(double height); // false when the height falls outside the bins
    bool add_sorted(Iterator first, Iterator last); // false when an endpoint is outside
    const std::vector<std::size_t>& counts() const { return counts_; }

private:
    const double* first_;
    const double* last_;
    bool right_closed_;
    bool include_lowest_;
    std::vector<std::size_t> counts_;
};

// Match the boundary tolerance used by graphics::hist for explicit breaks.
std::optional<std::vector<double>> histogram_breaks(const double* breaks, std::size_t size,
    double range, bool right_closed, bool include_lowest);

// Shannon entropy in nats divided by log(number of bins), as in lidR.
double normalized_entropy(const std::vector<std::size_t>& counts);

struct LadSummary {
    double minimum;
    double maximum;
    double mean;
    std::optional<double> cv;
    double sum;
};

// Apply the lidR LAD gap fraction to counts. Extinction includes layer thickness.
// Return no result if all layers are missing or the finite sum is unrepresentable.
std::optional<LadSummary> summarize_lad(const std::vector<std::size_t>& counts, double extinction);

} // namespace lidrmetrics

#endif
