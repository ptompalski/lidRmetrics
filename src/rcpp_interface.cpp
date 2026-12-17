#include <Rcpp.h>
#include <functional>
#include "box_dimension.h"
#include "height_distribution.h"
#include "lacunarity.h"
#include "returns.h"
#include "rumple.h"
#include "texture.h"
#include "vertical_profile.h"
#include "voxels.h"

// [[Rcpp::export]]
Rcpp::NumericVector box_counts_cpp(Rcpp::NumericVector x, Rcpp::NumericVector y,
                                   Rcpp::NumericVector z, Rcpp::NumericVector sizes,
                                   Rcpp::NumericVector origin) {
    return Rcpp::wrap(lidrmetrics::box_counts(x.begin(), y.begin(), z.begin(), x.size(),
                                            sizes.begin(), sizes.size(),
                                            {origin[0], origin[1], origin[2]}));
}

namespace {

constexpr R_xlen_t basic_size = 9;
constexpr R_xlen_t dispersion_size = 5;
constexpr R_xlen_t lmoments_size = 7;
constexpr R_xlen_t lad_size = 5;
constexpr R_xlen_t echo_size = 13;

// Convert R's missing cutoff to the kernel's unbounded lower limit.
double cutoff(double zmin) {
    return std::isnan(zmin) ? -std::numeric_limits<double>::infinity() : zmin;
}

// Validate the bin or voxel axis returned by the caller's R sequence.
bool strictly_increasing(const Rcpp::NumericVector& axis) {
    return std::adjacent_find(axis.begin(), axis.end(), std::greater_equal<double>()) == axis.end();
}

// Pass a borrowed typed pointer to the kernel. R wrappers validate the storage mode.
template <typename Function>
auto with_numeric_data(SEXP x, Function evaluate) {
    return TYPEOF(x) == INTSXP ? evaluate(INTEGER(x)) : evaluate(REAL(x));
}

// Build an R named list incrementally when the output size is known.
class MetricList {
public:
    explicit MetricList(R_xlen_t size) : values_(size), names_(size) {}

    template <typename T>
    void add(const Rcpp::String& name, const T& value) {
        names_[next_] = name;
        values_[next_] = value;
        ++next_;
    }

    R_xlen_t size() const { return next_; }

    Rcpp::List finish() {
        values_.names() = names_;
        return values_;
    }

private:
    Rcpp::List values_;
    Rcpp::CharacterVector names_;
    R_xlen_t next_ = 0;
};

// Build lidR-compatible positive-height bins, then return entropy or VCI.
template <typename T>
std::optional<double> entropy_result(lidrmetrics::Heights<T>& heights, double dz,
                                     double top, bool fixed, const Rcpp::Function& sequence,
                                     bool shared) {
    if (heights.maximum() <= 0 || heights.size() == 0 || top < 2 * dz) return NA_REAL;
    const double layers = std::ceil(top / dz);
    const double end = layers * dz;
    if (!std::isfinite(end) || layers >= INT_MAX) return std::nullopt;
    const Rcpp::NumericVector breaks = sequence(0, end, dz);
    if (breaks.size() < 3 || !strictly_increasing(breaks)) return std::nullopt;
    lidrmetrics::HeightBins bins(breaks.begin(), breaks.size(), false, false);
    if (shared && static_cast<std::size_t>(breaks.size()) < heights.size()) {
        const auto& sorted = heights.sorted();
        const auto first = std::upper_bound(sorted.begin(), sorted.end(), 0.0);
        const auto last = std::lower_bound(first, sorted.end(), breaks[breaks.size() - 1]);
        bins.add_sorted(first, last);
    } else {
        bool has_positive = false;
        heights.for_each([&](double z) {
            if (z <= 0 || (fixed && z >= top)) return;
            has_positive = true;
            bins.add(z);
        });
        // VCI's min() warns when the upper cutoff excludes every positive height.
        if (!has_positive) return std::nullopt;
    }
    const double entropy = lidrmetrics::normalized_entropy(bins.counts());
    return std::isnan(entropy) ? NA_REAL : entropy;
}

// Write the basic summary, preserving R's input endpoint types and count promotion.
template <typename T>
bool add_basic(MetricList& result, lidrmetrics::Heights<T>& heights) {
    const auto out = lidrmetrics::basic(heights);
    if (!out) return false;

    const bool count_fits = out->count <= static_cast<std::size_t>(INT_MAX);
    const Rcpp::RObject count = count_fits
        ? Rcpp::wrap(out->count ? static_cast<int>(out->count) : NA_INTEGER)
        : Rcpp::wrap(static_cast<double>(out->count));
    const auto endpoint = [&](double value) -> Rcpp::RObject {
        if (out->count == 0) return Rcpp::wrap(NA_REAL);
        return Rcpp::wrap(static_cast<T>(value));
    };
    const double variance = out->count > 1 ? out->variance : NA_REAL;
    const double sd = out->count > 1 ? std::sqrt(variance) : NA_REAL;
    result.add("n", count);
    result.add("zmax", endpoint(out->maximum));
    result.add("zmin", endpoint(out->minimum));
    result.add("zmean", out->count ? out->mean : NA_REAL);
    result.add("zvar", variance);
    result.add("zsd", sd);
    result.add("zcv", out->count > 1 ? sd / out->mean * 100 : NA_REAL);
    result.add("zskew", out->count ? out->skewness : NA_REAL);
    result.add("zkurt", out->count ? out->kurtosis : NA_REAL);
    return true;
}

// Append the requested type-7 percentiles in name order, using the cached height sort.
template <typename T>
void add_percentiles(MetricList& result, lidrmetrics::Heights<T>& heights,
                     const Rcpp::NumericVector& probabilities) {
    const auto& sorted = heights.sorted();
    const Rcpp::CharacterVector names = probabilities.names();
    for (R_xlen_t j = 0; j < probabilities.size(); ++j) {
        result.add(names[j], sorted.empty() ? NA_REAL
                                            : lidrmetrics::quantile_type7(sorted, probabilities[j]));
    }
}

// Append retained-point percentages in threshold order after counting above the mean.
template <typename T>
bool add_percabove(MetricList& result, lidrmetrics::Heights<T>& heights,
                   const Rcpp::NumericVector& threshold) {
    const auto n = heights.size();
    const double mean = n ? heights.mean() : R_NaN;
    if (n && !std::isfinite(mean)) return false;
    const auto percent = [&](double level) {
        return n ? static_cast<double>(heights.count_above(level)) / n * 100 : R_NaN;
    };
    const Rcpp::CharacterVector names = threshold.names();
    result.add("pzabovemean", percent(mean));
    for (R_xlen_t j = 0; j < threshold.size(); ++j) result.add(names[j], percent(threshold[j]));
    return true;
}

// Report height dispersion and append lidR entropy and optional VCI.
template <typename T>
bool add_dispersion(MetricList& result, lidrmetrics::Heights<T>& heights, double dz, double zmax,
                     const Rcpp::Function& sequence, bool shared) {
    const auto n = heights.size();
    const auto stats = n ? lidrmetrics::dispersion(heights)
                         : std::optional<lidrmetrics::Dispersion>{};
    if (n && !stats) return false;
    const auto deviation = [&]() -> Rcpp::RObject {
        if (!n) return Rcpp::wrap(NA_REAL);
        if (std::is_integral_v<T> && n % 2) {
            return Rcpp::wrap(static_cast<int>(stats->median_deviation));
        }
        return Rcpp::wrap(stats->median_deviation);
    };
    const auto entropy = entropy_result(heights, dz, heights.maximum(), false, sequence, shared);
    if (!entropy) return false;
    result.add("ziqr", n ? stats->iqr : NA_REAL);
    result.add("zMADmean", n ? stats->mean_deviation : NA_REAL);
    result.add("zMADmedian", deviation());
    result.add("CRR", n ? stats->relief_ratio : NA_REAL);
    result.add("zentropy", *entropy);
    if (!std::isnan(zmax)) {
        const auto vci = entropy_result(heights, dz, zmax, true, sequence, false);
        if (!vci) return false;
        result.add("VCI", *vci);
    }
    return true;
}

// Report cumulative height percentages using the same R-generated canopy breaks.
template <typename T>
bool add_canopy(MetricList& result, lidrmetrics::Heights<T>& heights, int intervals,
                const Rcpp::Function& sequence, bool shared) {
    const double minimum = heights.minimum();
    const double maximum = heights.maximum();
    if (heights.size() == 0 || minimum == maximum) {
        for (int j = 1; j < intervals; ++j) {
            result.add("zpcum" + std::to_string(j), heights.size() ? 0.0 : NA_REAL);
        }
    } else {
        const double range = maximum - minimum;
        const double step = range / intervals;
        if (!std::isfinite(step) || step == 0 ||
            (std::is_integral_v<T> && range > INT_MAX)) return false;
        // Use R's sequence rounding and final-break clamping.
        const Rcpp::NumericVector breaks = sequence(minimum, maximum, step);
        const auto density = lidrmetrics::canopy_density(heights, intervals, breaks.begin(),
                                                       breaks.size(), shared);
        for (int j = 1; j < intervals; ++j) {
            result.add("zpcum" + std::to_string(j), density[j - 1]);
        }
    }
    return true;
}

// Report sample L-moments and ratios, with the historical short sample schema.
template <typename T>
bool add_lmoments(MetricList& result, lidrmetrics::Heights<T>& heights) {
    const bool short_sample = heights.size() < 4;
    std::optional<std::array<double, 4>> moments = short_sample
        ? std::optional{std::array<double, 4>{NA_REAL, NA_REAL, NA_REAL, NA_REAL}}
        : lidrmetrics::lmoments(heights.sorted());
    if (!moments) return false;
    const auto [l1, l2, l3, l4] = *moments;
    result.add("L1", l1);
    result.add("L2", l2);
    result.add("L3", l3);
    result.add("L4", l4);
    result.add("Lskew", short_sample ? NA_REAL : l3 / l2);
    result.add("Lkurt", short_sample ? NA_REAL : l4 / l2);
    result.add("Lcoefvar", short_sample ? NA_REAL : l2 / l1);
    return true;
}

// Dispatch one height family after constructing a retained-height context.
template <typename T>
Rcpp::RObject height_result(const T* z, std::size_t size, double zmin, const std::string& family,
                            const Rcpp::NumericVector& probabilities, const Rcpp::NumericVector& threshold,
                            int intervals, double dz, double zmax, const Rcpp::Function& sequence) {
    lidrmetrics::Heights<T> heights(z, size, cutoff(zmin));
    if (!heights.valid()) return R_NilValue;
    if (family == "percentiles") {
        MetricList result(probabilities.size());
        add_percentiles(result, heights, probabilities);
        return result.finish();
    }
    if (family == "percabove") {
        MetricList result(threshold.size() + 1);
        if (add_percabove(result, heights, threshold)) return result.finish();
    } else if (family == "dispersion") {
        MetricList result(dispersion_size + !std::isnan(zmax));
        if (add_dispersion(result, heights, dz, zmax, sequence, false)) return result.finish();
    } else if (family == "canopydensity") {
        MetricList result(intervals - 1);
        if (add_canopy(result, heights, intervals, sequence, false)) return result.finish();
    } else if (family == "Lmoments") {
        MetricList result(lmoments_size);
        if (add_lmoments(result, heights)) return result.finish();
    }
    return R_NilValue;
}

// Bin retained heights using the boundary tolerance of R hist().
template <typename T>
std::optional<std::vector<std::size_t>> histogram_counts(lidrmetrics::Heights<T>& heights,
    const Rcpp::NumericVector& breaks, bool right, bool include_lowest, bool shared = false) {
    const double range = heights.maximum() - heights.minimum();
    if (std::is_integral_v<T> && breaks.size() <= 3 && range > INT_MAX) return std::nullopt;
    const auto edges = lidrmetrics::histogram_breaks(breaks.begin(), breaks.size(), range,
                                                    right, include_lowest);
    if (!edges) return std::nullopt;
    lidrmetrics::HeightBins bins(edges->data(), edges->size(), right, include_lowest);
    bool all_counted = true;
    if (shared && static_cast<std::size_t>(breaks.size()) < heights.size()) {
        const auto& sorted = heights.sorted();
        all_counted = bins.add_sorted(sorted.begin(), sorted.end());
    } else {
        heights.for_each([&](double z) { all_counted &= bins.add(z); });
    }
    if (!all_counted) return std::nullopt;
    return bins.counts();
}

// Append the five LAD summaries in their public order and units.
void write_lad(MetricList& result, double minimum, double maximum, double mean,
               double cv, double sum) {
    result.add("lad_min", minimum);
    result.add("lad_max", maximum);
    result.add("lad_mean", mean);
    result.add("lad_cv", cv);
    result.add("lad_sum", sum);
}

// Build a profile on the requested R breaks, then summarize retained foliage layers.
template <typename T, typename GetBreaks>
bool add_lad(MetricList& result, lidrmetrics::Heights<T>& heights, double extinction,
             GetBreaks profile_breaks, bool shared) {
    if (heights.size() <= 2) {
        write_lad(result, NA_REAL, NA_REAL, NA_REAL, NA_REAL, NA_REAL);
        return true;
    }
    const Rcpp::RObject axis = profile_breaks(static_cast<T>(heights.minimum()),
                                             static_cast<T>(heights.maximum()));
    if (axis.isNULL()) {
        write_lad(result, NA_REAL, NA_REAL, R_NaN, NA_REAL, 0);
        return true;
    }
    const Rcpp::NumericVector breaks(axis);
    if (breaks.size() < 3 || !strictly_increasing(breaks)) return false;
    const auto counts = histogram_counts(heights, breaks, true, true, shared);
    if (!counts) return false;
    const auto profile = lidrmetrics::summarize_lad(*counts, extinction);
    if (!profile) return false;
    write_lad(result, profile->minimum, profile->maximum, profile->mean,
              profile->cv.value_or(NA_REAL), profile->sum);
    return true;
}

// Express the share of retained points in a bin as a percentage.
double interval_percentage(std::size_t count, std::size_t total) {
    return total ? static_cast<double>(count) / total * 100 : 0;
}

// Write the echo class counts, valid-record percentages and ratios.
void add_echo(MetricList& result, const lidrmetrics::EchoCounts& counts, std::size_t n) {
    const auto count = [&](int value) { return n ? value : NA_INTEGER; };
    const auto percent = [&](int value) {
        if (!n) return NA_REAL;
        return counts.valid ? static_cast<double>(value) / counts.valid * 100 : R_NaN;
    };
    const auto ratio = [](int numerator, int denominator) {
        return denominator ? static_cast<double>(numerator) / denominator : NA_REAL;
    };
    result.add("n_first", count(counts.first));
    result.add("n_intermediate", count(counts.intermediate));
    result.add("n_last", count(counts.last));
    result.add("n_single", count(counts.single));
    result.add("n_multiple", count(counts.multiple));
    result.add("p_first", percent(counts.first));
    result.add("p_intermidiate", percent(counts.intermediate));
    result.add("p_last", percent(counts.last));
    result.add("p_single", percent(counts.single));
    result.add("p_multiple", percent(counts.multiple));
    result.add("ratio_last_first", ratio(counts.last, counts.first));
    result.add("ratio_intermediate_first", ratio(counts.intermediate, counts.first));
    result.add("ratio_multiple_single", ratio(counts.multiple, counts.single));
}

// Assemble a metric set from shared height summaries and optional return counts.
template <typename T>
Rcpp::RObject set_result(lidrmetrics::Heights<T>& heights, const Rcpp::NumericVector& probabilities,
    const Rcpp::NumericVector& threshold, int intervals, double dz,
    const Rcpp::NumericVector& breaks, const Rcpp::CharacterVector& interval_names,
    const Rcpp::Function& sequence, const Rcpp::Function& profile_breaks,
    const std::optional<lidrmetrics::SetReturnCounts>& returns, const Rcpp::NumericVector& keep) {
    R_xlen_t return_size = 0;
    if (returns) {
        const auto& numbers = returns->numbers;
        const auto observed = std::count_if(numbers.begin(), numbers.end(),
                                            [](int count) { return count > 0; });
        const auto n = keep.size() ? keep.size() : observed;
        if (!n) return R_NilValue;
        return_size = echo_size + n;
    }
    const R_xlen_t size = basic_size + probabilities.size() + threshold.size() + 1 +
        dispersion_size + (intervals - 1) + lmoments_size + lad_size + interval_names.size() +
        return_size;
    MetricList result(size);
    if (!add_basic(result, heights)) return R_NilValue;
    add_percentiles(result, heights, probabilities);
    if (!add_percabove(result, heights, threshold) ||
        !add_dispersion(result, heights, dz, NA_REAL, sequence, true) ||
        !add_canopy(result, heights, intervals, sequence, true)) return R_NilValue;
    // Reserve declined L-moments for the R wrapper instead of recomputing the whole set.
    const R_xlen_t lmoments_start = result.size();
    const bool lmoments_declined = !add_lmoments(result, heights);
    if (lmoments_declined) {
        for (const char* name : {"L1", "L2", "L3", "L4", "Lskew", "Lkurt", "Lcoefvar"}) {
            result.add(name, NA_REAL);
        }
    }

    // The set's dz controls dispersion. LAD uses the standalone defaults.
    if (heights.size() > 2 && heights.maximum() - std::max(heights.minimum(), 2.0) >= INT_MAX) {
        return R_NilValue;
    }
    if (!add_lad(result, heights, 0.5, profile_breaks, true)) return R_NilValue;
    if (heights.size()) {
        const auto counts = histogram_counts(heights, breaks, false, false, true);
        if (!counts) return R_NilValue;
        for (R_xlen_t j = 0; j < interval_names.size(); ++j) {
            result.add(interval_names[j], interval_percentage((*counts)[j], heights.size()));
        }
    } else {
        for (R_xlen_t j = 0; j < interval_names.size(); ++j) result.add(interval_names[j], 0.0);
    }
    if (returns) {
        add_echo(result, returns->echo, heights.size());
        if (keep.size()) {
            const Rcpp::CharacterVector names = keep.names();
            for (R_xlen_t j = 0; j < keep.size(); ++j) {
                const auto number = static_cast<std::size_t>(keep[j]);
                const int count = keep[j] == number ? returns->numbers[number] : 0;
                result.add(names[j], count ? count : NA_INTEGER);
            }
        } else {
            for (std::size_t j = 0; j < returns->numbers.size(); ++j) {
                if (const int count = returns->numbers[j]) {
                    result.add("n_return_" + std::to_string(j), count);
                }
            }
        }
    }
    Rcpp::List out = result.finish();
    if (lmoments_declined) out.attr("lmoments_fallback") = static_cast<int>(lmoments_start + 1);
    return out;
}

} // namespace

// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector lacunarity_cpp(Rcpp::NumericVector x, Rcpp::NumericVector y,
                                   Rcpp::NumericVector z, double voxel_size,
                                   Rcpp::IntegerVector sizes, double zmin,
                                   Rcpp::NumericVector origin, Rcpp::IntegerVector dimensions) {
    std::optional<std::array<int, 3>> shape;
    if (dimensions.size()) {
        shape = std::array<int, 3>{dimensions[0], dimensions[1], dimensions[2]};
    }
    return Rcpp::wrap(lidrmetrics::lacunarity(x.begin(), y.begin(), z.begin(), x.size(),
                                            voxel_size, sizes.begin(), sizes.size(), cutoff(zmin),
                                            {origin[0], origin[1], origin[2]}, shape));
}

// Run the basic height kernel for an R integer or double vector.
// [[Rcpp::export(rng = false)]]
SEXP basic_cpp(SEXP z, double zmin) {
    const auto size = static_cast<std::size_t>(XLENGTH(z));
    const auto evaluate = [&](const auto* values) -> Rcpp::RObject {
        lidrmetrics::Heights heights(values, size, cutoff(zmin));
        if (!heights.valid()) return R_NilValue;
        MetricList result(basic_size);
        if (!add_basic(result, heights)) return R_NilValue;
        return result.finish();
    };
    return TYPEOF(z) == INTSXP ? evaluate(INTEGER(z)) : evaluate(REAL(z));
}

// Run an integrated metric set. When requested, also return set 3's input heights and HOME order.
// [[Rcpp::export(rng = false)]]
SEXP metric_set_cpp(SEXP z, double zmin, Rcpp::NumericVector probabilities,
                    Rcpp::NumericVector threshold, int intervals, double dz,
                    Rcpp::NumericVector breaks, Rcpp::CharacterVector interval_names,
                    Rcpp::Function sequence, Rcpp::Function profile_breaks,
                    SEXP returns, SEXP totals, Rcpp::NumericVector keep,
                    bool prepare_set3 = false) {
    return with_numeric_data(z, [&](const auto* values) -> Rcpp::RObject {
        const auto size = static_cast<std::size_t>(XLENGTH(z));
        std::vector<int> order;
        lidrmetrics::Heights heights(values, size, cutoff(zmin), prepare_set3 ? &order : nullptr);
        if (!heights.valid()) return R_NilValue;
        std::optional<lidrmetrics::SetReturnCounts> counts;
        if (!Rf_isNull(returns)) {
            counts = with_numeric_data(returns, [&](const auto* rn) {
                return with_numeric_data(totals, [&](const auto* nr) {
                    return lidrmetrics::count_set_returns(heights, rn, nr);
                });
            });
            if (!counts) return R_NilValue;
        }
        const auto metrics = set_result(heights, probabilities, threshold, intervals, dz, breaks,
                                        interval_names, sequence, profile_breaks, counts, keep);
        if (!prepare_set3 || metrics.isNULL()) return metrics;

        // KDE receives the retained heights in input order, as in the standalone wrapper.
        Rcpp::RObject retained(z);
        if (heights.size() != size) {
            retained = Rf_allocVector(TYPEOF(z), heights.size());
            with_numeric_data(retained, [&](auto* out) {
                heights.for_each([&](auto height) { *out++ = height; });
            });
        }
        return Rcpp::List::create(Rcpp::_["metrics"] = metrics, Rcpp::_["heights"] = retained,
                                  Rcpp::_["order"] = Rcpp::IntegerVector(order.begin(), order.end()));
    });
}

// Run a single distribution or dispersion family for an R height vector.
// [[Rcpp::export(rng = false)]]
SEXP height_statistics_cpp(SEXP z, double zmin, const std::string& family,
                           Rcpp::NumericVector probabilities, Rcpp::NumericVector threshold,
                           int intervals, double dz, double zmax, Rcpp::Function sequence) {
    const auto size = static_cast<std::size_t>(XLENGTH(z));
    if (TYPEOF(z) == INTSXP) {
        return height_result(INTEGER(z), size, zmin, family, probabilities, threshold,
                             intervals, dz, zmax, sequence);
    }
    return height_result(REAL(z), size, zmin, family, probabilities, threshold,
                         intervals, dz, zmax, sequence);
}

// Count an already-filtered return and pulse-total pair of vectors.
// [[Rcpp::export(rng = false)]]
SEXP echo_cpp(SEXP returns, SEXP totals) {
    const auto n = static_cast<std::size_t>(XLENGTH(returns));
    const auto counts = with_numeric_data(returns, [&](const auto* rn) {
        return with_numeric_data(totals, [&](const auto* nr) {
            return lidrmetrics::count_echoes(rn, nr, n);
        });
    });
    if (!counts) return R_NilValue;
    MetricList result(echo_size);
    add_echo(result, *counts, n);
    return result.finish();
}

// Return the LAS category counts indexed from zero in a native table.
// [[Rcpp::export(rng = false)]]
SEXP return_counts_cpp(SEXP returns) {
    const auto counts = with_numeric_data(returns, [&](const auto* values) {
        return lidrmetrics::count_return_numbers(values, XLENGTH(returns));
    });
    if (!counts) return R_NilValue;
    return Rcpp::IntegerVector(counts->begin(), counts->end());
}

// Report bin percentages on caller-provided explicit height breaks.
// [[Rcpp::export(rng = false)]]
SEXP interval_cpp(SEXP z, Rcpp::NumericVector breaks, bool right) {
    return with_numeric_data(z, [&](const auto* values) -> Rcpp::RObject {
        lidrmetrics::Heights heights(values, XLENGTH(z), cutoff(NA_REAL));
        if (!heights.valid()) return R_NilValue;
        const auto counts = histogram_counts(heights, breaks, right, false);
        if (!counts) return R_NilValue;
        Rcpp::NumericVector out(counts->size());
        std::transform(counts->begin(), counts->end(), out.begin(), [&](std::size_t count) {
            return interval_percentage(count, heights.size());
        });
        return out;
    });
}

// Bind R profile break generation to the standalone LAD kernel.
// [[Rcpp::export(rng = false)]]
SEXP lad_cpp(SEXP z, SEXP dz, double extinction, SEXP z0, Rcpp::Function profile_breaks) {
    return with_numeric_data(z, [&](const auto* values) -> Rcpp::RObject {
        lidrmetrics::Heights heights(values, XLENGTH(z), cutoff(NA_REAL));
        if (!heights.valid()) return R_NilValue;
        MetricList result(lad_size);
        const auto axis = [&](auto minimum, auto maximum) {
            return profile_breaks(minimum, maximum, dz, z0);
        };
        if (!add_lad(result, heights, extinction, axis, false)) return R_NilValue;
        return result.finish();
    });
}

// Use a supplied height order or build one, then return the selected R height.
// [[Rcpp::export(rng = false)]]
SEXP home_cpp(SEXP z, SEXP intensity, double zmin, SEXP order = R_NilValue) {
    const auto size = static_cast<std::size_t>(XLENGTH(z));
    const auto index = with_numeric_data(z, [&](const auto* heights) {
        return with_numeric_data(intensity, [&](const auto* values) {
            if (Rf_isNull(order)) return lidrmetrics::home(heights, values, size, cutoff(zmin));
            return lidrmetrics::home_from_order(heights, values, size, INTEGER(order), XLENGTH(order));
        });
    });
    if (!index) return R_NilValue;
    // Subsetting a data-frame column returns an unnamed height of its original type.
    if (*index == size) {
        return Rcpp::List::create(Rcpp::_["HOME"] = Rcpp::RObject(Rf_allocVector(TYPEOF(z), 0)));
    }
    const Rcpp::RObject height = TYPEOF(z) == INTSXP ? Rcpp::wrap(INTEGER(z)[*index])
                                                    : Rcpp::wrap(REAL(z)[*index]);
    return Rcpp::List::create(Rcpp::_["HOME"] = height);
}

// Return the one-based highest-point indices in input order.
// [[Rcpp::export(rng = false)]]
SEXP rumple_indices_cpp(SEXP x, SEXP y, SEXP z, double pixel_size) {
    if (TYPEOF(x) != REALSXP || TYPEOF(y) != REALSXP || TYPEOF(z) != REALSXP ||
        XLENGTH(x) != XLENGTH(z) || XLENGTH(y) != XLENGTH(z)) return R_NilValue;

    const auto indices = lidrmetrics::rumple_indices(REAL(x), REAL(y), REAL(z),
                                                     XLENGTH(z), pixel_size);
    if (!indices) return R_NilValue;
    Rcpp::IntegerVector selected(Rcpp::no_init(indices->size()));
    std::transform(indices->begin(), indices->end(), selected.begin(), [](int i) { return i + 1; });
    return selected;
}

// Score the unmodified triangle mesh returned by geometry::delaunayn().
// [[Rcpp::export(rng = false)]]
double rumple_area_cpp(Rcpp::IntegerMatrix triangles, Rcpp::NumericMatrix xyz) {
    if (triangles.ncol() != 3 || xyz.ncol() != 3 || xyz.nrow() < 3) {
        Rcpp::stop("Expected three triangle index columns and at least three XYZ points.");
    }
    return lidrmetrics::rumple_area_ratio(triangles.begin(), triangles.nrow(),
                                         xyz.begin(), xyz.nrow());
}

// Convert native canopy maxima to R coordinates and row-major heights.
// [[Rcpp::export(rng = false)]]
SEXP texture_canopy_cpp(SEXP x, SEXP y, SEXP z, double pixel_size, double zmin,
                        bool allow_gaps = false) {
    if (TYPEOF(x) != REALSXP || TYPEOF(y) != REALSXP || TYPEOF(z) != REALSXP ||
        XLENGTH(x) != XLENGTH(z) || XLENGTH(y) != XLENGTH(z)) return R_NilValue;
    const auto grid = lidrmetrics::canopy_maxima(REAL(x), REAL(y), REAL(z), XLENGTH(z),
                                                  pixel_size, cutoff(zmin), allow_gaps);
    if (!grid) return R_NilValue;
    return Rcpp::List::create(Rcpp::_["rows"] = grid->rows, Rcpp::_["columns"] = grid->columns,
                              Rcpp::_["xmin"] = grid->xmin, Rcpp::_["ymax"] = grid->ymax,
                              Rcpp::_["heights"] = Rcpp::wrap(grid->heights));
}

// Summarize symmetric vertical pairs from the R wrapper's quantized canopy.
// [[Rcpp::export(rng = false)]]
SEXP texture_glcm_cpp(Rcpp::IntegerVector levels, int columns) {
    if (columns <= 0) return R_NilValue;
    const auto result = lidrmetrics::default_texture(levels.begin(), levels.size(), columns);
    if (!result) return R_NilValue;
    return Rcpp::List::create(
        Rcpp::_["glcm_contrast"] = result->contrast,
        Rcpp::_["glcm_dissimilarity"] = result->dissimilarity,
        Rcpp::_["glcm_homogeneity"] = result->homogeneity,
        Rcpp::_["glcm_ASM"] = result->asm_value,
        Rcpp::_["glcm_entropy"] = result->entropy,
        Rcpp::_["glcm_mean"] = result->mean,
        Rcpp::_["glcm_variance"] = result->variance,
        Rcpp::_["glcm_correlation"] = result->correlation);
}

// Round points to voxels and summarize sparse occupancy on the original R axes.
// The optional axis callback replaces the native seq() rule in tests.
// [[Rcpp::export(rng = false)]]
SEXP voxels_cpp(Rcpp::NumericVector x, Rcpp::NumericVector y, Rcpp::NumericVector z,
                double vox_size, double zmin, Rcpp::Function histogram,
                Rcpp::Nullable<Rcpp::Function> axis = R_NilValue, bool enl = false) {
    const auto occupied = lidrmetrics::occupied_voxels(x.begin(), y.begin(), z.begin(),
                                                       z.size(), vox_size, cutoff(zmin));
    if (!occupied) return Rcpp::wrap(false);
    if (occupied->empty()) return R_NilValue;

    const auto make_axis = [&](double from, double to) -> std::optional<Rcpp::NumericVector> {
        if (axis.isNotNull()) {
            return Rcpp::NumericVector(Rcpp::Function(axis)(from, to, vox_size));
        }
        const auto values = lidrmetrics::regular_axis(from, to, vox_size);
        if (!values) return std::nullopt;
        return Rcpp::NumericVector(values->begin(), values->end());
    };
    const auto grid_axis = [&](auto member) {
        const auto bounds = std::minmax_element(occupied->begin(), occupied->end(),
            [&](const auto& a, const auto& b) { return a.*member < b.*member; });
        return make_axis((*bounds.first).*member, (*bounds.second).*member);
    };
    const auto axis_x = grid_axis(&lidrmetrics::Voxel::x);
    const auto axis_y = grid_axis(&lidrmetrics::Voxel::y);
    const auto z_bounds = std::minmax_element(occupied->begin(), occupied->end(),
        [](const auto& a, const auto& b) { return a.z < b.z; });
    const auto axis_z = make_axis(z_bounds.first->z, z_bounds.second->z);
    if (!axis_x || !axis_y || !axis_z) return Rcpp::wrap(false);
    const Rcpp::NumericVector& grid_x = *axis_x;
    const Rcpp::NumericVector& grid_y = *axis_y;
    const Rcpp::NumericVector& grid_z = *axis_z;
    if (!strictly_increasing(grid_x) || !strictly_increasing(grid_y) ||
        !strictly_increasing(grid_z)) {
        return Rcpp::wrap(false);
    }
    const auto counts = lidrmetrics::count_voxels(*occupied, grid_x.begin(), grid_x.size(),
        grid_y.begin(), grid_y.size(), grid_z.begin(), grid_z.size());
    const auto n = occupied->size();

    double rumple = NA_REAL;
    double sd = NA_REAL;
    double cv = NA_REAL;
    if (n > 2 && grid_z.size() > 1) {
        const auto bins = lidrmetrics::voxel_histogram(*occupied, grid_z.begin(), grid_z.size(),
                                                      z_bounds.second->z - z_bounds.first->z);
        const auto profile = [&] {
            if (bins) {
                return lidrmetrics::vertical_structure(bins->data(), grid_z.begin(),
                                                       bins->size(), vox_size);
            }
            // Let R handle unusual bin boundaries and report its original diagnostics.
            Rcpp::NumericVector heights(n);
            std::transform(occupied->begin(), occupied->end(), heights.begin(),
                           [](const auto& voxel) { return voxel.z; });
            const Rcpp::IntegerVector counts = histogram(heights, grid_z);
            return lidrmetrics::vertical_structure(counts.begin(), grid_z.begin(),
                                                   counts.size(), vox_size);
        }();
        rumple = profile.rumple;
        if (!std::isnan(profile.sd)) {
            sd = profile.sd;
            cv = profile.cv;
        }
    }
    const auto percentage = [](long double count, long double total) {
        return static_cast<double>(count) / static_cast<double>(total) * 100;
    };
    const auto class_percentage = [&](long double count) {
        return count > 0 && counts.total > 2
            ? percentage(count, counts.under_canopy + counts.open_gap) : NA_REAL;
    };
    const Rcpp::RObject count = n <= static_cast<std::size_t>(INT_MAX)
        ? Rcpp::wrap(static_cast<int>(n)) : Rcpp::wrap(static_cast<double>(n));
    auto result = Rcpp::List::create(
        Rcpp::_["vn"] = count,
        Rcpp::_["vFRall"] = percentage(n, counts.total),
        Rcpp::_["vFRcanopy"] = percentage(n, counts.under_canopy),
        Rcpp::_["vzrumple"] = rumple,
        Rcpp::_["vzsd"] = sd,
        Rcpp::_["vzcv"] = cv,
        Rcpp::_["OpenGapSpace"] = class_percentage(counts.open_gap),
        Rcpp::_["ClosedGapSpace"] = class_percentage(counts.closed_gap),
        Rcpp::_["Euphotic"] = class_percentage(counts.euphotic),
        Rcpp::_["Oligophotic"] = class_percentage(counts.oligophotic));
    if (enl) {
        result.push_back(lidrmetrics::effective_voxel_layers(*occupied), "ENL2");
    }
    return result;
}
