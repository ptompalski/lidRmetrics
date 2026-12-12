#ifndef LIDRMETRICS_VERTICAL_PROFILE_H
#define LIDRMETRICS_VERTICAL_PROFILE_H

#include "heights.h"

namespace lidrmetrics {

class HeightBins {
public:
    using Iterator = std::vector<double>::const_iterator;

    HeightBins(const double* breaks, std::size_t size, bool right_closed, bool include_lowest)
        : first_(breaks), last_(breaks + size - 1), right_closed_(right_closed),
          include_lowest_(include_lowest), counts_(size - 1) {}

    bool add(double height);
    bool add_sorted(Iterator first, Iterator last);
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

double normalized_entropy(const std::vector<std::size_t>& counts);

struct LadSummary {
    double minimum;
    double maximum;
    double mean;
    std::optional<double> cv;
    double sum;
};

std::optional<LadSummary> summarize_lad(const std::vector<std::size_t>& counts, double extinction);

} // namespace lidrmetrics

#endif
