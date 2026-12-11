#include "layout_swarm_stratified.h"
#include "util.h"

#include <Rcpp.h>

// stratified swarm layout --------------------------------------------------------------

//' Stratified swarm layout
//' @param xs_list <list of [numeric]> list of vectors of sorted x values
//' @param xsize <positive scalar [numeric]> horizontal spacing between dots
//' @param ysize <positive scalar [numeric]> vertical spacing between dots
//' @param signed_side <scalar [integer]> which side to place dots on?
//' -  `0` = both
//' -  `1` = above
//' - `-1` = below
//' @param strata <scalar [numeric]> size of the y grid (corresponding to 1 + the number of adjacent
//' rows above or below this row that could overlap with dots in this row).
//' @returns <[data.frame]> data frame with columns x and y giving the new positions
//' @noRd
// [[Rcpp::export(rng = false)]]
SEXP stratified_swarm_(
  const std::vector<Rcpp::NumericVector>& xs_list,
  const double xsize,
  const double ysize,
  const int signed_side,
  const std::ptrdiff_t strata
) {
  auto [x, y] = StratifiedSwarm{
    xs_list,
    xsize,
    ysize,
    signed_side,
    strata,
    Rcpp::checkUserInterrupt
  }.place_dots();

  return Rcpp::DataFrame::create(
    Rcpp::Named("x") = x,
    Rcpp::Named("y") = y
  );
}

// swarm cluster recentering ------------------------------------------------------------

//' Re-center contiguous clusters around their mean y position so that
//' small clusters are visually centered (rather than e.g. a cluster of
//' two points having one point on the origin line and one above it)
//' @param x sorted numeric vector of dot positions
//' @param y sorted numeric vector of dot heights, same length as x
//' @returns modified `y`
//' @noRd
// [[Rcpp::export(rng = false)]]
SEXP recenter_swarm_clusters_(
  const Rcpp::NumericVector x_vec,
  const Rcpp::NumericVector y_vec,
  const double binwidth
) {
  const auto n = ssize_(x_vec);

  auto* const x = x_vec.cbegin();
  auto y_out = Rcpp::clone(y_vec);
  auto* const y = y_out.begin();

  auto bin_sum = 0.0;
  auto bin_start = 0_z;
  for (auto bin_end = 1_z; bin_end <= n; ++bin_end) {
    bin_sum += y[bin_end - 1_z];
    if (bin_end == n || x[bin_end] - x[bin_end - 1_z] >= binwidth) {
      const auto mean = bin_sum / static_cast<double>(bin_end - bin_start);
      for (auto i = bin_start; i < bin_end; ++i) y[i] -= mean;
      bin_start = bin_end;
      bin_sum = 0.0;
    }
  }
  return y_out;
}

struct Bin {
  double x;
  std::ptrdiff_t n;
  double weight;
  double halfwidth;
  std::ptrdiff_t step[2];
};

// [[Rcpp::export(rng = false)]]
SEXP iterative_nudge_(const Rcpp::NumericVector xs) {
  auto bins = std::vector<Bin>{};
  bins.reserve(xs.size());
  for (const auto x : xs) bins.emplace_back(Bin{x, 1_z, 1.0, 0.5, {1_z, 1_z}});

  for (auto cur = bins.begin(); cur != bins.end();) {
    auto next = cur + cur->step[FWD];
    if (next == bins.end()) break;

    if (cur->x + cur->halfwidth + next->halfwidth > next->x) {
      const auto old_lower = cur->x - cur->halfwidth;
      const auto new_weight = cur->weight + next->weight;
      cur->x = cur->x * (cur->weight / new_weight) + next->x * (next->weight / new_weight);
      cur->n += next->n;
      cur->weight = new_weight;
      cur->halfwidth += next->halfwidth;
      cur->step[FWD] += next->step[FWD];
      if (cur != bins.begin() && cur->x - cur->halfwidth < old_lower) {
        cur -= cur->step[REV];
      }
    } else {
      next->step[REV] = cur->step[FWD];
      cur = next;
    }
  }

  auto xouts = Rcpp::NumericVector(xs.size());
  auto xout = xouts.begin();
  for (auto cur = bins.begin(); cur != bins.end(); cur += cur->step[FWD]) {
    const auto x_0 = cur->x - cur->halfwidth * (cur->n - 1_z) / cur->n;
    const auto width = cur->halfwidth * 2.0 / cur->n;
    for (auto i = 0_z; i < cur->n; ++i) {
      *xout = x_0 + width * i;
      ++xout;
    }
  }

  return xouts;
}


//       0     1     2     3
//     __ __ __ __x__ __ __ __

//       0     1     2     3     4
//        __ __ __ __x__ __ __ __
