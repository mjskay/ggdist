#include "ggdist/detail-EpsEquivalent.h"
#include "ggdist/detail-literals.h"

#include <Rcpp.h>

#include <algorithm>

using namespace ggdist::detail::literals;
using EpsDouble = ggdist::detail::EpsDouble;

// wilkinson-esque methods ------------------------------------------------------------

// [[Rcpp::export(rng = false)]]
Rcpp::IntegerVector wilkinson_bin_to_right_(const Rcpp::NumericVector& x, const double width) {
  const auto n = x.size();

  auto bins = Rcpp::IntegerVector(n);
  auto current_bin = 1_z;
  auto next_bin_start = EpsDouble{x[0] + width};

  bins[0] = 1_z;
  for (auto i = 1_z; i < n; ++i) {
    if (EpsDouble{x[i]} >= next_bin_start) {
      ++current_bin;
      next_bin_start = EpsDouble{x[i] + width};
    }
    bins[i] = current_bin;
  }

  return bins;
}

// [[Rcpp::export(rng = false)]]
Rcpp::IntegerVector wilkinson_sweep_back_(
  const Rcpp::NumericVector& x,
  const Rcpp::IntegerVector& old_bins,
  const Rcpp::NumericVector& old_bin_left,
  const Rcpp::NumericVector& bin_right,
  const double binwidth,
  const double first_slack
) {
  const auto n_bin = old_bin_left.size();
  if (n_bin < 2_z) return old_bins;

  // we subtract epsilon from width because we don't want to move a bin back so far it drops all
  // values it had, so our max movement width == binwidth - 1 epsilon
  const auto width = EpsDouble{binwidth} - EpsDouble{binwidth}.eps();
  auto bin_left = std::vector<EpsDouble>(old_bin_left.cbegin(), old_bin_left.cend());

  // determine slack for each bin: the distance each bin could be moved left
  auto slack = std::vector<EpsDouble>(n_bin);
  // first bin should not be moved so far that it is removed altogether
  slack[0] = std::min(EpsDouble{first_slack}, width);
  // slack on all other bins is the distance between bins
  for (auto bini = 1_z; bini < n_bin; bini++) {
    const auto min_bin_left = bin_left[bini - 1] + width;
    slack[bini] = bin_left[bini] - min_bin_left;
  }

  // find regions (as [lo, hi)) with slack of at least 1.25 binwidth on either side and balance them
  // by moving bins in that region left, starting from the right.
  for (auto lo = n_bin - 1_z; lo > 0_z; --lo) {
    auto hi = lo;

    // amount we want to move left is the extra space at the end of the last bin in this region
    auto move_left = bin_left[hi] + width - bin_right[hi];
    if (move_left <= 0_ed) continue;

    // determine the lower limit of the region and the total slack of the region, which is the max
    // distance we could move bins to the left
    auto total_slack = 0_ed;
    for (; lo > 0_z && slack[lo] <= width * 1.25; --lo) {
      total_slack += slack[lo];
    }
    if (lo == hi) continue;

    // slack on first bin is half the remaining slack; this makes it so that in the worst case we
    // compromise between first and last bins having an edge flush to the first / last data value
    slack[lo] = std::min(slack[lo], std::max((move_left - total_slack) / 2_ed, 0_ed));
    total_slack += slack[lo];
    move_left = std::min(move_left, total_slack);

    // move bins left, using up slack until we have achieved our desired total move_left amount
    for (auto bini = hi; bini >= lo && move_left >= 0_ed; --bini) {
      bin_left[bini] -= move_left;
      move_left -= slack[bini];
    }
  }

  // re-assign bin numbers to data values
  const auto n = x.size();
  auto bins = Rcpp::IntegerVector(n);
  auto next_bini = 1_z;
  for (auto xi = 0_z; xi < n; ++xi) {
    while (next_bini < n_bin && bin_left[next_bini] <= EpsDouble{x[xi]}) ++next_bini;
    bins[xi] = next_bini;  // because R is 1-indexed, next_bini is also the current bin number in R
  }

  return bins;
}

// bin nudging ------------------------------------------------------------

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
SEXP nudge_bins_(
  const Rcpp::NumericVector xs, const double width, const Rcpp::NumericVector weights
) {
  if (xs.size() <= 1_z) return xs;

  // Construct initial bin groups, each containing one bin positioned at its desired center
  auto groups = std::vector<BinGroup>{};
  groups.reserve(xs.size());
  for (auto i = 0_z; i < xs.size(); ++i) {
    groups.emplace_back(xs[i], 0.0, weights[i], 1_z);
  }

  // Iteratively refine the bin groups by merging adjacent overlapping groups. We proceed from the
  // left to the right, merging the next group into the current one if they overlap (and stepping
  // backward if that causes the left edge of this group to move backward). We progressively build
  // up a weighted mean of bin offsets as we merge bin groups, which gives us the value minimizing
  // the weighted mean-squared error of the offsets in a group without revisiting all points in each
  // bin group when we merge two groups.
  for (
    auto group = groups.begin(), next_group = group + 1;
    next_group != groups.end();
    next_group = group + group->n
  ) {
    // x position of a dot added at the end of this group
    const auto next_x_in_group = group->x0 + width * group->n;
    if (next_x_in_group + group->offset > next_group->x0 + next_group->offset) {
      // This bin group overlaps the next group, so merge them.
      // Adjust the next group's `offset` to be relative to next value in the current group's
      // sequence of `x` positions before we merge them.
      next_group->offset += next_group->x0 - next_x_in_group;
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
