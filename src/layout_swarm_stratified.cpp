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

/// A single bin (if `n == 1`) or the first bin in a contiguous group of `n` bins (if `n > 1`).
/// Within a vector of `BinGroup`s, only the first bin in a contiguous group has valid values of
/// `offset` and `weight`, and only the first and last have valid values of `n`. The first bin in a
/// group is at `first.x0 + first.offset` and the next `n - 1` bins in the group are at `first.x0 +
/// first.offset + width * i` for `i` in `1` to `n - 1`.
struct BinGroup {
  /// Desired x position of the center of this bin.
  double x0;
  /// If first bin in a group: offset of the midpoint of the first bin in this group from its `x0`.
  double offset;
  /// If first bin in a group: total weight of this group of bins.
  double weight;
  /// If first (or last) bin in a group: number of bins in this group.
  std::ptrdiff_t n;
};

// [[Rcpp::export(rng = false)]]
SEXP iterative_nudge_(
  const Rcpp::NumericVector xs, const double width, const Rcpp::NumericVector weights
) {
  if (xs.size() <= 1) return xs;

  // Construct initial bin groups containing one bin each, positioned at its desired center
  auto groups = std::vector<BinGroup>{};
  groups.reserve(xs.size());
  for (auto i = 0_z; i < xs.size(); ++i) {
    groups.emplace_back(BinGroup{xs[i], 0.0, weights[i], 1_z});
  }

  // Iteratively refine the bin groups by merging adjacent overlapping bins. We progressively build
  // up a weighted mean of bin offsets as we merge bin groups, which gives us the value minimizing
  // the mean-squared error of the offsets in a group without revisiting all points in each bin
  // group when we merge two groups.
  for (
    auto group = groups.begin(), next_group = group + 1;
    next_group != groups.end();
    next_group = group + group->n
  ) {
    // Minimum x0 of a dot added at the end of this group: all offsets in a group are relative to a
    // sequence of `x0`s starting from the beginning of the group with exactly `width` between
    // consecutive values.
    const auto min_next_x0 = group->x0 + width * group->n;
    if (min_next_x0 + group->offset > next_group->x0 + next_group->offset) {
      // This bin group overlaps the next one, so merge them.
      // Adjust the next group's `offset` to be relative to next value in the current group's
      // sequeunce of `x0`s before we merge them.
      next_group->offset += next_group->x0 - min_next_x0;
      // To avoid visiting every group member when groups are merged, we only update `offset` and
      // `weight` for the first member of each group, and we only update `n` for the first and last
      // members of each group. Values of those elements for interior bins in a group are invalid.
      const auto old_offset = group->offset;
      const auto new_weight = group->weight + next_group->weight;
      group->offset =
        group->offset * (group->weight / new_weight) +
        next_group->offset * (next_group->weight / new_weight);
      group->weight = new_weight;
      // Update number of bins in this group. We also update the n for the last bin in the group so
      // that we can use it to step backward if necessary.
      group->n += next_group->n;
      auto last_in_group = group + group->n - 1_z;
      last_in_group->n = group->n;
      // If the offset decreased, we might have moved the group backwards far enough to overlap the
      // previous group, so we step back to check for that overlap in the next loop iteration.
      if (group != groups.begin() && group->offset < old_offset) group -= (group - 1_z)->n;
    } else {
      group = next_group;
    }
  }

  // Write out the nudged bin locations by applying each group's offset to the bins in that group
  auto xouts = Rcpp::NumericVector(xs.size());
  auto xout = xouts.begin();
  for (auto group = groups.begin(); group != groups.end(); group += group->n) {
    const auto first_x = group->x0 + group->offset;
    for (auto i = 0_z; i < group->n; ++i) {
      *xout = first_x + width * i;
      ++xout;
    }
  }

  return xouts;
}
