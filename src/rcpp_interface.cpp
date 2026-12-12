#include <Rcpp.h>
#include <functional>
#include "height_distribution.h"
#include "returns.h"
#include "vertical_profile.h"
#include "voxels.h"

namespace {

double cutoff(double zmin) {
    return std::isnan(zmin) ? -std::numeric_limits<double>::infinity() : zmin;
}

template <typename Height>
std::optional<std::size_t> home_index(const Height* z, SEXP intensity, double zmin) {
    const auto size = static_cast<std::size_t>(XLENGTH(intensity));
    if (TYPEOF(intensity) == INTSXP) {
        return lidrmetrics::home(z, INTEGER(intensity), size, cutoff(zmin));
    }
    return lidrmetrics::home(z, REAL(intensity), size, cutoff(zmin));
}

bool strictly_increasing(const Rcpp::NumericVector& axis) {
    return std::adjacent_find(axis.begin(), axis.end(), std::greater_equal<double>()) == axis.end();
}

template <typename Function>
auto with_numeric_data(SEXP x, Function evaluate) {
    return TYPEOF(x) == INTSXP ? evaluate(INTEGER(x)) : evaluate(REAL(x));
}

template <typename T>
std::optional<double> entropy_result(lidrmetrics::Heights<T>& heights, double dz,
                                     double top, bool fixed, const Rcpp::Function& sequence) {
    if (heights.maximum() <= 0 || heights.size() == 0 || top < 2 * dz) return NA_REAL;
    const double layers = std::ceil(top / dz);
    const double end = layers * dz;
    if (!std::isfinite(end) || layers >= INT_MAX) return std::nullopt;
    const Rcpp::NumericVector breaks = sequence(0, end, dz);
    if (breaks.size() < 3 || !strictly_increasing(breaks)) return std::nullopt;
    lidrmetrics::HeightBins bins(breaks.begin(), breaks.size(), false, false);
    bool has_positive = false;
    heights.for_each([&](double z) {
        if (z <= 0 || (fixed && z >= top)) return;
        has_positive = true;
        bins.add(z);
    });
    // VCI's min() warns when the upper cutoff excludes every positive height.
    if (!has_positive) return std::nullopt;
    const double entropy = lidrmetrics::normalized_entropy(bins.counts());
    return std::isnan(entropy) ? NA_REAL : entropy;
}

template <typename T>
Rcpp::RObject basic_result(lidrmetrics::Heights<T>& heights) {
    const auto out = lidrmetrics::basic(heights);
    if (!out) return R_NilValue;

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
    return Rcpp::List::create(
        Rcpp::_["n"] = count,
        Rcpp::_["zmax"] = endpoint(out->maximum),
        Rcpp::_["zmin"] = endpoint(out->minimum),
        Rcpp::_["zmean"] = out->count ? out->mean : NA_REAL,
        Rcpp::_["zvar"] = variance,
        Rcpp::_["zsd"] = sd,
        Rcpp::_["zcv"] = out->count > 1 ? sd / out->mean * 100 : NA_REAL,
        Rcpp::_["zskew"] = out->count ? out->skewness : NA_REAL,
        Rcpp::_["zkurt"] = out->count ? out->kurtosis : NA_REAL);
}

template <typename T>
Rcpp::List percentile_result(lidrmetrics::Heights<T>& heights,
                             const Rcpp::NumericVector& probabilities) {
    const auto& sorted = heights.sorted();
    Rcpp::List result(probabilities.size());
    for (R_xlen_t j = 0; j < probabilities.size(); ++j) {
        result[j] = sorted.empty() ? NA_REAL : lidrmetrics::quantile_type7(sorted, probabilities[j]);
    }
    result.names() = probabilities.names();
    return result;
}

template <typename T>
Rcpp::RObject percabove_result(lidrmetrics::Heights<T>& heights, const Rcpp::NumericVector& threshold) {
    const auto n = heights.size();
    const double mean = n ? heights.mean() : R_NaN;
    if (n && !std::isfinite(mean)) return R_NilValue;
    const auto percent = [&](double level) {
        return n ? static_cast<double>(heights.count_above(level)) / n * 100 : R_NaN;
    };
    Rcpp::List out(threshold.size() + 1);
    out[0] = percent(mean);
    for (R_xlen_t j = 0; j < threshold.size(); ++j) out[j + 1] = percent(threshold[j]);
    const Rcpp::CharacterVector names = threshold.names();
    Rcpp::CharacterVector result_names(threshold.size() + 1);
    result_names[0] = "pzabovemean";
    std::copy(names.begin(), names.end(), result_names.begin() + 1);
    out.names() = result_names;
    return out;
}

template <typename T>
Rcpp::RObject dispersion_result(lidrmetrics::Heights<T>& heights, double dz, double zmax,
                                const Rcpp::Function& sequence) {
    const auto n = heights.size();
    const auto stats = n ? lidrmetrics::dispersion(heights)
                         : std::optional<lidrmetrics::Dispersion>{};
    if (n && !stats) return R_NilValue;
    const auto deviation = [&]() -> Rcpp::RObject {
        if (!n) return Rcpp::wrap(NA_REAL);
        if (std::is_integral_v<T> && n % 2) {
            return Rcpp::wrap(static_cast<int>(stats->median_deviation));
        }
        return Rcpp::wrap(stats->median_deviation);
    };
    const auto entropy = entropy_result(heights, dz, heights.maximum(), false, sequence);
    if (!entropy) return R_NilValue;
    Rcpp::List out = Rcpp::List::create(
        Rcpp::_["ziqr"] = n ? stats->iqr : NA_REAL,
        Rcpp::_["zMADmean"] = n ? stats->mean_deviation : NA_REAL,
        Rcpp::_["zMADmedian"] = deviation(),
        Rcpp::_["CRR"] = n ? stats->relief_ratio : NA_REAL,
        Rcpp::_["zentropy"] = *entropy);
    if (!std::isnan(zmax)) {
        const auto vci = entropy_result(heights, dz, zmax, true, sequence);
        if (!vci) return R_NilValue;
        out.push_back(*vci, "VCI");
    }
    return out;
}

template <typename T>
Rcpp::RObject canopy_result(lidrmetrics::Heights<T>& heights, int intervals,
                            const Rcpp::Function& sequence, bool shared) {
    const double minimum = heights.minimum();
    const double maximum = heights.maximum();
    Rcpp::List out(intervals - 1);
    if (heights.size() == 0 || minimum == maximum) {
        std::fill(out.begin(), out.end(), Rcpp::wrap(heights.size() ? 0.0 : NA_REAL));
    } else {
        const double range = maximum - minimum;
        const double step = range / intervals;
        if (!std::isfinite(step) || step == 0 ||
            (std::is_integral_v<T> && range > INT_MAX)) return R_NilValue;
        // Use R's sequence rounding and final-break clamping.
        const Rcpp::NumericVector breaks = sequence(minimum, maximum, step);
        const auto density = lidrmetrics::canopy_density(heights, intervals, breaks.begin(),
                                                       breaks.size(), shared);
        for (int j = 0; j < intervals - 1; ++j) out[j] = density[j];
    }
    Rcpp::CharacterVector names(intervals - 1);
    for (int j = 0; j < intervals - 1; ++j) names[j] = "zpcum" + std::to_string(j + 1);
    out.names() = names;
    return out;
}

template <typename T>
Rcpp::RObject lmoments_result(lidrmetrics::Heights<T>& heights) {
    if (heights.size() < 4) {
        return Rcpp::List::create(Rcpp::_["L1"] = NA_REAL, Rcpp::_["L2"] = NA_REAL,
            Rcpp::_["L3"] = NA_REAL, Rcpp::_["L4"] = NA_REAL, Rcpp::_["Lskew"] = NA_REAL,
            Rcpp::_["Lkurt"] = NA_REAL, Rcpp::_["Lcoefvar"] = NA_REAL);
    }
    const auto result = lidrmetrics::lmoments(heights.sorted());
    if (!result) return R_NilValue;
    const auto [l1, l2, l3, l4] = *result;
    return Rcpp::List::create(Rcpp::_["L1"] = l1, Rcpp::_["L2"] = l2,
        Rcpp::_["L3"] = l3, Rcpp::_["L4"] = l4, Rcpp::_["Lskew"] = l3 / l2,
        Rcpp::_["Lkurt"] = l4 / l2, Rcpp::_["Lcoefvar"] = l2 / l1);
}

template <typename T>
Rcpp::RObject height_result(const T* z, std::size_t size, double zmin, const std::string& family,
                            const Rcpp::NumericVector& probabilities, const Rcpp::NumericVector& threshold,
                            int intervals, double dz, double zmax, const Rcpp::Function& sequence) {
    lidrmetrics::Heights<T> heights(z, size, cutoff(zmin));
    if (!heights.valid()) return R_NilValue;
    if (family == "percentiles") return percentile_result(heights, probabilities);
    if (family == "percabove") return percabove_result(heights, threshold);
    if (family == "dispersion") return dispersion_result(heights, dz, zmax, sequence);
    if (family == "canopydensity") return canopy_result(heights, intervals, sequence, false);
    if (family == "Lmoments") return lmoments_result(heights);
    if (family != "all") Rcpp::stop("Unknown height metric family");

    const auto basic = basic_result(heights);
    if (basic.isNULL()) return R_NilValue;
    const auto percentiles = percentile_result(heights, probabilities);
    const auto above = percabove_result(heights, threshold);
    const auto dispersion = dispersion_result(heights, dz, zmax, sequence);
    if (above.isNULL() || dispersion.isNULL()) return R_NilValue;
    const auto canopy = canopy_result(heights, intervals, sequence, true);
    if (canopy.isNULL()) return R_NilValue;
    return Rcpp::List::create(Rcpp::_["basic"] = basic, Rcpp::_["percentiles"] = percentiles,
        Rcpp::_["percabove"] = above, Rcpp::_["dispersion"] = dispersion,
        Rcpp::_["canopydensity"] = canopy, Rcpp::_["Lmoments"] = lmoments_result(heights));
}

template <typename T>
std::optional<std::vector<std::size_t>> histogram_counts(lidrmetrics::Heights<T>& heights,
    const Rcpp::NumericVector& breaks, bool right, bool include_lowest) {
    const double range = heights.maximum() - heights.minimum();
    if (std::is_integral_v<T> && breaks.size() <= 3 && range > INT_MAX) return std::nullopt;
    const auto edges = lidrmetrics::histogram_breaks(breaks.begin(), breaks.size(), range,
                                                    right, include_lowest);
    if (!edges) return std::nullopt;
    lidrmetrics::HeightBins bins(edges->data(), edges->size(), right, include_lowest);
    bool all_counted = true;
    heights.for_each([&](double z) { all_counted &= bins.add(z); });
    if (!all_counted) return std::nullopt;
    return bins.counts();
}

Rcpp::List lad_result(double minimum, double maximum, double mean, double cv, double sum) {
    return Rcpp::List::create(Rcpp::_["lad_min"] = minimum, Rcpp::_["lad_max"] = maximum,
        Rcpp::_["lad_mean"] = mean, Rcpp::_["lad_cv"] = cv, Rcpp::_["lad_sum"] = sum);
}

} // namespace

// [[Rcpp::export(rng = false)]]
SEXP basic_cpp(SEXP z, double zmin) {
    const auto size = static_cast<std::size_t>(XLENGTH(z));
    const auto evaluate = [&](const auto* values) -> Rcpp::RObject {
        lidrmetrics::Heights heights(values, size, cutoff(zmin));
        if (!heights.valid()) return R_NilValue;
        return basic_result(heights);
    };
    return TYPEOF(z) == INTSXP ? evaluate(INTEGER(z)) : evaluate(REAL(z));
}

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

// [[Rcpp::export(rng = false)]]
SEXP echo_cpp(SEXP returns, SEXP totals) {
    const auto n = static_cast<std::size_t>(XLENGTH(returns));
    const auto counts = with_numeric_data(returns, [&](const auto* rn) {
        return with_numeric_data(totals, [&](const auto* nr) {
            return lidrmetrics::count_echoes(rn, nr, n);
        });
    });
    if (!counts) return R_NilValue;
    const auto count = [&](int value) { return n ? value : NA_INTEGER; };
    const auto percent = [&](int value) {
        if (!n) return NA_REAL;
        return counts->valid ? static_cast<double>(value) / counts->valid * 100 : R_NaN;
    };
    const auto ratio = [](int numerator, int denominator) {
        return denominator ? static_cast<double>(numerator) / denominator : NA_REAL;
    };
    return Rcpp::List::create(
        Rcpp::_["n_first"] = count(counts->first),
        Rcpp::_["n_intermediate"] = count(counts->intermediate),
        Rcpp::_["n_last"] = count(counts->last),
        Rcpp::_["n_single"] = count(counts->single),
        Rcpp::_["n_multiple"] = count(counts->multiple),
        Rcpp::_["p_first"] = percent(counts->first),
        Rcpp::_["p_intermidiate"] = percent(counts->intermediate),
        Rcpp::_["p_last"] = percent(counts->last),
        Rcpp::_["p_single"] = percent(counts->single),
        Rcpp::_["p_multiple"] = percent(counts->multiple),
        Rcpp::_["ratio_last_first"] = ratio(counts->last, counts->first),
        Rcpp::_["ratio_intermediate_first"] = ratio(counts->intermediate, counts->first),
        Rcpp::_["ratio_multiple_single"] = ratio(counts->multiple, counts->single));
}

// [[Rcpp::export(rng = false)]]
SEXP return_counts_cpp(SEXP returns) {
    const auto counts = with_numeric_data(returns, [&](const auto* values) {
        return lidrmetrics::count_return_numbers(values, XLENGTH(returns));
    });
    if (!counts) return R_NilValue;
    Rcpp::IntegerVector out(std::count_if(counts->begin(), counts->end(),
                                         [](int count) { return count > 0; }));
    std::copy_if(counts->begin(), counts->end(), out.begin(), [](int count) { return count > 0; });
    return out;
}

// [[Rcpp::export(rng = false)]]
SEXP interval_cpp(SEXP z, Rcpp::NumericVector breaks, bool right) {
    return with_numeric_data(z, [&](const auto* values) -> Rcpp::RObject {
        lidrmetrics::Heights heights(values, XLENGTH(z), cutoff(NA_REAL));
        if (!heights.valid()) return R_NilValue;
        const auto counts = histogram_counts(heights, breaks, right, false);
        if (!counts) return R_NilValue;
        Rcpp::NumericVector out(counts->size());
        std::transform(counts->begin(), counts->end(), out.begin(), [&](std::size_t count) {
            return static_cast<double>(count) / heights.size() * 100;
        });
        return out;
    });
}

// [[Rcpp::export(rng = false)]]
SEXP lad_cpp(SEXP z, SEXP dz, double extinction, SEXP z0, Rcpp::Function profile_breaks) {
    return with_numeric_data(z, [&](const auto* values) -> Rcpp::RObject {
        using Height = std::decay_t<decltype(*values)>;
        lidrmetrics::Heights heights(values, XLENGTH(z), cutoff(NA_REAL));
        if (!heights.valid()) return R_NilValue;
        const Rcpp::RObject axis = profile_breaks(static_cast<Height>(heights.minimum()),
                                                 static_cast<Height>(heights.maximum()), dz, z0);
        if (axis.isNULL()) return lad_result(NA_REAL, NA_REAL, R_NaN, NA_REAL, 0);
        const Rcpp::NumericVector breaks(axis);
        if (breaks.size() < 3 || !strictly_increasing(breaks)) return R_NilValue;
        const auto counts = histogram_counts(heights, breaks, true, true);
        if (!counts) return R_NilValue;
        const auto profile = lidrmetrics::summarize_lad(*counts, extinction);
        if (!profile) return R_NilValue;
        return lad_result(profile->minimum, profile->maximum, profile->mean,
                          profile->cv.value_or(NA_REAL), profile->sum);
    });
}

// [[Rcpp::export(rng = false)]]
SEXP home_cpp(SEXP z, SEXP intensity, double zmin) {
    const auto index = TYPEOF(z) == INTSXP
        ? home_index(INTEGER(z), intensity, zmin)
        : home_index(REAL(z), intensity, zmin);
    if (!index) return R_NilValue;
    // Subsetting a data-frame column returns an unnamed height of its original type.
    if (*index == static_cast<std::size_t>(XLENGTH(z))) {
        return Rcpp::List::create(Rcpp::_["HOME"] = Rcpp::RObject(Rf_allocVector(TYPEOF(z), 0)));
    }
    const Rcpp::RObject height = TYPEOF(z) == INTSXP ? Rcpp::wrap(INTEGER(z)[*index])
                                                    : Rcpp::wrap(REAL(z)[*index]);
    return Rcpp::List::create(Rcpp::_["HOME"] = height);
}

// [[Rcpp::export(rng = false)]]
SEXP voxels_cpp(Rcpp::NumericVector x, Rcpp::NumericVector y, Rcpp::NumericVector z,
                double vox_size, double zmin, Rcpp::Function axis, Rcpp::Function histogram) {
    const auto occupied = lidrmetrics::occupied_voxels(x.begin(), y.begin(), z.begin(),
                                                       z.size(), cutoff(zmin));
    if (!occupied) return Rcpp::wrap(false);
    if (occupied->empty()) return R_NilValue;

    const auto grid_axis = [&](auto member) -> Rcpp::NumericVector {
        const auto bounds = std::minmax_element(occupied->begin(), occupied->end(),
            [&](const auto& a, const auto& b) { return a.*member < b.*member; });
        return axis((*bounds.first).*member, (*bounds.second).*member, vox_size);
    };
    const auto grid_x = grid_axis(&lidrmetrics::Voxel::x);
    const auto grid_y = grid_axis(&lidrmetrics::Voxel::y);
    const auto grid_z = grid_axis(&lidrmetrics::Voxel::z);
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
        Rcpp::NumericVector heights(n);
        std::transform(occupied->begin(), occupied->end(), heights.begin(),
                       [](const auto& voxel) { return voxel.z; });
        const Rcpp::IntegerVector bins = histogram(heights, grid_z);
        const auto profile = lidrmetrics::vertical_structure(bins.begin(), grid_z.begin(),
                                                            bins.size(), vox_size);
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
    return Rcpp::List::create(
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
}
