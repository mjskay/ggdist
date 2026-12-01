#pragma once

#include "util.h"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <functional>
#include <iterator>
#include <map>
#include <ostream>
#include <queue>
#include <set>
#include <tuple>
#include <utility>
#include <vector>

#include <Rcpp.h>

// compact swarm layout --------------------------------------------------------------

/// Stackable compact swarm layout
///
/// Does compact swarm layout by recursively searching contiguous regions of unplaced dots for the
/// lowest next dot.
///
/// When we place a dot, we add the contiguous region of unplaced dots just above and just below
/// that dot (between the just placed dot and its adjacent-in-x already-placed dots) to a priority
/// queue, prioritized by our current best guess at the minimum position of the next dot in that
/// region. Since unplaced regions are between two adjacent already-placed dots, the height of the
/// lowest dot in a region as a function of x value is generally well-behaved enough to use golden
/// section search to efficiently find the lowest dot in a region without checking all dots in a
/// region. We use the priority queue to find the unplaced region with the lowest unplaced dot, then
/// split the unplaced region into the contiguous regions above and below the newly-placed dot back
/// to the queue (to scale to layouts with many dots, the algorithm avoids splitting narrow unplaced
/// regions with many dots in them as this can lead to a very large queue).
///
/// Positions of placed dots are stored in a `frontier` if dots along the top edge of the swarm. As
/// dots are placed, we prune dots from the frontier that will never collide with any remaining
/// dots, which speeds up checks for collisions when determining the height a dot would be placed
/// at.
///
/// Dots can be grouped, and groups of dots are stacked. Stacking is achieved by queueing regions
/// for each group separately and applying a penalty to regions in the queue based on how far up in
/// the stacking order its group is.
/// @tparam Doubles Input and output datatype for vectors of `double`s. Must be a contiguous
/// container (in the STL sense) of `double`s and must have a constructor that takes a single
/// integer and yields a container of that size. Examples include `std::vector<double>` and
/// `Rcpp::NumericVector`.
template<typename Doubles>
class CompactSwarm {
  // CONSTANTS -----------------------------------------------------------------------------------
  /// Max width of a "narrow" unplaced region.
  /// Regions are considered "narrow" if their normalized width is <= `narrow_binwidth`. Used to
  /// decide when to split an unplaced region or not (see `queue_region()`).
  static constexpr double narrow_binwidth = 0.5;
  /// Max number of elements in a narrow unplaced region that we will split.
  /// Narrow regions <= this size may be split; narrow regions > this size are not split. Used to
  /// decide when to split an unplaced region or not (see `queue_region()`). Empirically 8 seems to
  /// be a decent tradeoff between splitting and not splitting.
  static constexpr std::ptrdiff_t narrow_split_size = 8_z;

  // TYPES ---------------------------------------------------------------------------------------
  /// A group of normalized x values to place
  using Xs = std::vector<double>;
  /// Iterator pointing to a normalized x value
  using XIt = Xs::iterator;
  /// Vector of groups
  using Groups = std::vector<Xs>;
  /// Iterator pointing to a Group
  using GroupIt = Groups::iterator;

  /// An unplaced region containing one or more dots.
  /// Represents all unplaced dots from one group in the half-open interval [xi_1, xi_2).
  struct Unplaced {
    /// First unplaced dot in this region.
    XIt xi_1;
    /// First unplaced dot after this region.
    XIt xi_2;
    /// Current guess at the y value the lowest dot in this region would be placed at.
    double y;
    /// Group-specific penalty applied to `y` when queueing it for placement.
    double penalty;

    /// A region of unplaced dots in the plot.
    Unplaced(
      const XIt xi_1,
      const XIt xi_2,
      const double y,
      const double penalty
    ) noexcept
      : xi_1{xi_1},
        xi_2{xi_2},
        y{y},
        penalty{penalty} {};

    /// Order unplaced regions by their `y` value (accounting for group penalties).
    friend auto operator>(const Unplaced& u1, const Unplaced& u2) noexcept -> bool {
      const auto y1 = u1.y + u1.penalty;
      const auto y2 = u2.y + u2.penalty;
      // NOTE: *u2.xi_1 and *u1.xi_1 are deliberately swapped so that we pick the higher x value
      // on ties to be consistent with unimodal_min()
      return std::tie(y1, u1.penalty, *u2.xi_1) > std::tie(y2, u2.penalty, *u1.xi_1);
    }
  };

  /// A placed dot.
  /// A dot that has been placed in a particular y location on one side of the plot.
  struct Dot {
    /// Normalized x position
    double x;
    /// Normalized y position
    double y;

    constexpr Dot(const double x, const double y) noexcept
      : x{x}, y{y} {};

    /// Order dots by their x value then by y value.
    friend constexpr auto operator<(const Dot& d1, const Dot& d2) noexcept -> bool {
      return std::tie(d1.x, d1.y) < std::tie(d2.x, d2.y);
    }
  };

  /// Frontier of placed dots on one side of the plot.
  struct Frontier {
   private:
    using TopDots = std::map<double, Dot>;

    /// Dots along the top edge of the frontier ordered by their left edge.
    TopDots top_dots;

   public:
    class iterator {
     private:
      typename TopDots::iterator it;

     public:
      using iterator_category = std::forward_iterator_tag;
      using value_type = Dot;
      using difference_type = typename TopDots::iterator::difference_type;
      using pointer = Dot*;
      using reference = Dot&;

      iterator() = default;
      iterator(const typename TopDots::iterator it)
        : it(it) {}

      reference operator*() const {
        return it->second;
      }
      pointer operator->() const {
        return &it->second;
      }
      iterator& operator++() {
        ++it;
        return *this;
      }
      iterator operator++(int) {
        iterator tmp = *this;
        ++(*this);
        return tmp;
      }
      friend bool operator==(const iterator& x, const iterator& y) {
        return x.it == y.it;
      }
      friend bool operator!=(const iterator& a, const iterator& b) {
        return !(a == b);
      }
    };

    /// Add a dot to the frontier.
    /// Adds the interval `[x - 0.5, x + 0.5)` to the frontier containing the dot `{x, y}`.
    /// @param x normalized x position of dot to add to the frontier
    /// @param y normalized y position of dot to add to the frontier
    void insert(const double x, const double y) {
      // Rcpp::Rcout << "INSERT [" << x - 0.5 << "\t" << x << "\t" << x + 0.5 << ") = \t" << y << std::endl;
      const auto lo = x - 0.5;
      const auto hi = x + 0.5;
      auto [it, _] = top_dots.insert_or_assign(lo, Dot{x, y});

      // remove prior dot if needed
      if (it != top_dots.begin()) {
        auto it_m1 = std::prev(it);
        if (it_m1 != top_dots.begin()) {
          auto it_m2 = std::prev(it_m1);
          if (it_m2->second.y > it_m1->second.y && x - it_m2->second.x <= std::sqrt(3)) {
            it = top_dots.erase(it_m1);
          }
        }
      }

      // remove dots the new dot covers
      auto old_dot = it->second;
      for (++it; it != top_dots.end() && it->first < hi; it = top_dots.erase(it)) {
        // Rcpp::Rcout << "REMOVE [" << it->first << "\t" << it->second.x << "\t\t)" << std::endl;
        old_dot = it->second;
      }

      if (old_dot.x <= x) return;
      if (it != top_dots.end()) {
        if (it->first <= hi) return;
        if (it->second.y > old_dot.y && it->first - hi <= std::sqrt(3.0) / 2.0) return;
      }
      // the last old dot we removed has its right edge beyond the right edge of the new dot, and
      // there is a gap until the next dot.
      // Rcpp::Rcout << "    -> [" << hi << "\t" << old_dot.x << "\t\t)" << std::endl;
      top_dots.insert(it, {hi, old_dot});
    }

    /// Find the first dot in the frontier intersecting this dot
    auto first_intersecting(const double x) -> iterator {
      auto it = iterator{top_dots.upper_bound(x - 1.5)};
      while (it != end() && it->x <= x - 1.0) ++it;
      if (it != end() && it->x >= x + 1.0) it = end();
      return it;
    }

    auto begin() -> iterator {
      return top_dots.begin();
    }
    auto end() -> iterator {
      return top_dots.end();
    }
  };

  // CONSTRUCTORS ---------------------------------------------------------------------------------
 public:
  /// Initialize the compact swarm algorithm.
  CompactSwarm(
    const std::vector<Doubles>& xs_list,
    const double xsize,
    const double ysize,
    const int signed_side,
    const double group_penalty,
    const std::function<void()>& check_interrupt = []() {}
  )
    : xs_list{xs_list},
      xsize{xsize},
      ysize{ysize},
      both{signed_side == 0},
      side{Side::from_signed(signed_side)},
      group_penalty{group_penalty},
      check_interrupt{check_interrupt}
  {
    groups.reserve(xs_list.size());
    for (const auto& xs : xs_list) {
      auto& group = groups.emplace_back();
      group.reserve(xs.size());
      for (const auto x : xs) {
        // we divide by xsize here so that all the distance calculations for checking
        // overlaps can be done in standardized units of 1 dot diameter, then we
        // multiply final positions by xsize and ysize before final output.
        group.emplace_back(x / xsize);
      }
    }
  };

  // FIELDS ---------------------------------------------------------------------------------
 private:
  // Inputs
  /// List of unnormalized x values for in each group.
  const std::vector<Doubles>& xs_list;
  /// Size of dots in the x dimension.
  const double xsize;
  /// Size of dots in the y dimension.
  const double ysize;
  /// Are we placing dots on both sides?
  const bool both;
  /// Side we are placing on (always `TOP` if `both` is `false`).
  const Side side;
  /// Group placement penalty.
  /// Placement penalty (as a proportion of dot height, `ysize`) for a dot from group `i` being
  /// placed before a dot from group `i - 1`. The y height of dots in group `i` will have a penalty
  /// of `group_penalty` rows more than group `i - 1` when added to the queue.
  /// - Maximum value is `1`, which means a dot in group `i` cannot be placed at height `y` until
  ///   all dots in group `i - 1` up to height `y + 1` have been placed. This ensures groups are
  ///   stacked in order but often produces white gaps.
  /// - A value of 0 means no penalty.
  /// - A reasonable value is usually around `0.5`, which allows dots in group `i` to be placed even
  ///   if some dots from group `i - 1` will overlap the area directly above it.
  const double group_penalty;
  /// Callback used to check for interrupts during processing
  const std::function<void()>& check_interrupt;

  // Outputs
  /// Total number of dots.
  const std::ptrdiff_t n = sum_sizes(xs_list);
  /// Unnormalized x values.
  Doubles out_x = Doubles(n);
  /// Unnormalized y values.
  Doubles out_y = Doubles(n);
  /// C array backing `out_x`
  double* const out_x_arr = out_x.begin();
  /// C array backing `out_y`
  double* const out_y_arr = out_y.begin();

  /// Index of the next-to-be-placed value in out_x and out_y
  std::ptrdiff_t i = 0_z;

  /// Groups of normalized x values we are currently placing.
  /// Groups are ordered from first placed to last. The x values in each group are normalized so
  /// that a distance of 1 is one dot diameter (`xsize`) and sorted in increasing order.
  Groups groups;

  /// "Frontier" of placed dots
  /// Contains placed dots in increasing x order. Used to find the lowest placed point for dots.
  /// Automatically pruned to remove dots we will never need to check them again.
  Frontier frontier[2];

  /// Priority queue of regions to search for the lowest dot to place next.
  std::priority_queue<Unplaced, std::vector<Unplaced>, std::greater<Unplaced>> next_unplaced;

  // PRIVATE METHODS -----------------------------------------------------------------------------
 private:
  /// `min()` with quasi-random tiebreaking.
  /// Used to ensure dots with tied lowest `y` positions are distributed more evenly on the top and
  /// bottom sides of dotplots when `both` is `true`.
  TiebreakMin tiebreak_min;

  /// The placement penalty for a given group.
  /// @param groupi Iterator to a group.
  auto penalty_for(const GroupIt groupi) const noexcept -> double {
    return (groupi - groups.begin()) * group_penalty;
  }

  /// Find the minimum y placement of a dot on one side of the chart.
  /// Checks along the `frontier` to determine the lowest point a dot with the given `x` value can
  /// be placed at without intersecting already-placed dots.
  /// @param x normalized x value of dot to attempt to place.
  /// @param s side to search on.
  /// @returns the lowest `y` value that `x` can be placed at on Side `s` without intersecting
  /// anything in the `frontier`. Normalized `y` positions are always non-negative values that
  /// increase positively away from the axis (i.e. they are negated if `s == BTM`).
  auto min_dot_y(const double x, const Side s) -> double {
    auto y = 0.0;

    for (
      auto existing_dot = frontier[s].first_intersecting(x);
      existing_dot != frontier[s].end();
    ) {
      const auto x_distance = std::abs(x - existing_dot->x);
      if (x_distance >= 1.0) break;  // all further dots must be out of range

      y = std::max(y, std::sqrt(1.0 - sq(x_distance)) + existing_dot->y);
      ++existing_dot;
    }

    // We round y values to the relative epsilon of the nearest whole row height to improve layout
    // of very regular data (e.g. uniform quantiles). This creates ties in y heights that can be
    // broken systematically rather than as a side effect of float precision. This isn't a perfect
    // solution --- better to use other methods (e.g. stratified swarm) on regular data anyway.
    y -= std::remainder(y, relative_eps(std::max(1.0, std::round(y))));
    return y;
  }

  /// Find the minimum y placement of a dot in an unplaced region on one side of the chart.
  /// Finds the `x` value of the dot in the region [xi_1, xi_2) with the lowest possible `y`
  /// position on Side `s`.
  /// @param xi_1 lower limit of values to search
  /// @param xi_2 upper limit of values to search
  /// @param s side to search on.
  /// @returns `{y, xi, s}` Iterator `xi` to the lowest `x` value in [xi_1, xi_2) and the `y`
  /// position it would be placed at on Side `s`. `y` positions are always increasing positively
  /// away from the axis (i.e. they are negated if `s == BTM`).
  auto min_region_y(const XIt xi_1, const XIt xi_2, const Side s) -> std::tuple<double, XIt, Side> {
    const auto [y, xi] =
      unimodal_min(xi_1, xi_2, [this, s](const double x) { return min_dot_y(x, s); });
    return {y, xi, s};
  }

  /// Find the minimum y placement of a dot in an unplaced region.
  /// Finds the `x` value of the dot in the region [xi_1, xi_2) with the lowest possible `y`
  /// position. If `both` is `true`, searches both sides and returns the minimum of both.
  /// @param xi_1 lower limit of values to search
  /// @param xi_2 upper limit of values to search
  /// @returns `{y, xi, s}` Iterator `xi` to the lowest `x` value in [xi_1, xi_2) and the `y`
  /// position it would be placed at on Side `s`. `y` positions are always increasing positively
  /// away from the axis (i.e. they are negated if `s == BTM`).
  auto min_region_y(const XIt xi_1, const XIt xi_2) -> std::tuple<double, XIt, Side> {
    if (both) {
      return tiebreak_min(min_region_y(xi_1, xi_2, TOP), min_region_y(xi_1, xi_2, BTM));
    } else {
      return min_region_y(xi_1, xi_2, side);
    }
  }

  /// Create and enqueue the unplaced region [xi_1, xi_2) for future search.
  /// @tparam guess If `true` (the default), produces a guess for lower limit of `y` before
  /// enqueuing. If `false`, does not calculate an initial guess at best placement: just enters 0.0
  /// as the "best guess", which will cause the lowest dot in this region to be recalculated later.
  /// @param xi_1 lower limit of region.
  /// @param xi_2 upper limit of region.
  /// @param penalty the group placement penalty applied to dots in this region.
  template<bool guess = true>
  void queue_region(XIt xi_1, XIt xi_2, const double penalty) {
    if (xi_2 <= xi_1) return;

    if constexpr (guess) {
      const auto [y, xi, s] = min_region_y(xi_1, xi_2);
      next_unplaced.emplace(xi_1, xi_2, y, penalty);
    } else {
      next_unplaced.emplace(xi_1, xi_2, 0.0, penalty);
    }
  }

  /// Place a dot
  /// Places a dot in `out_x_arr` and `out_y_arr` and updates the `frontier`
  /// accordingly.
  /// @param x normalized x position to place dot at
  /// @param y normalized y position to place dot at
  /// @param s Side to place dot on
  void place_dot(const double x, const double y, const Side s) {
    // update the frontier
    frontier[s].insert(x, y);
    // when placing on both sides, the opposite frontier shares all points within 1 unit
    // of the axis since these can collide with dots on the other side.
    if (both && y < 1) frontier[!s].insert(x, -y);

    // output the non-normalized x and y positions
    out_x_arr[i] = x * xsize;
    out_y_arr[i] = y * ysize * s.direction();
    ++i;

    if (i % 1024_z == 0_z) check_interrupt();
  }

  // PUBLIC METHODS -----------------------------------------------------------------------------
 public:
  /// Run the compact swarm algorithm.
  /// @returns [x, y] The x and y positions of placed dots.
  auto place_dots() -> std::pair<Doubles, Doubles> {
    // Build initial queue of regions >= binwidth wide to search from each group.
    // When placing the first row on both sides, we can skip by a value between 1 (next dot can be
    // right next to previous) and sqrt(3) (the spacing of a hexagonal circle packing). Somewhere
    // in between is usually best to reduce visual artifacts, e.g. PHI or sqrt(2).
    constexpr auto skip = PHI; // value between 0 and 2
    const auto skip_distance = both ? std::sqrt(1.0 + skip) : std::sqrt(3.0 - skip);
    const auto group0 = groups.begin();
    for (auto groupi = group0; groupi != groups.end(); ++groupi) {
      const auto penalty = penalty_for(groupi);

      for (auto xi_1 = groupi->begin(); xi_1 != groupi->end();) {
        const auto xi_2 = std::lower_bound(xi_1, groupi->end(), *xi_1 + skip_distance);

        // We can quickly place a row of non-overlapping dots from the first group at the base of
        // the plot and enqueue the regions between each of those dots. We don't place anything
        // from the other groups yet since their placements must account for the group penalties.
        if (groupi == group0) {
          place_dot(*xi_1, 0.0, side);
          ++xi_1;  // so that we queue (xi_1, xi_2) instead of [xi_1, xi_2) below.
        }

        // We queue without guessing here because:
        // - for the first group, the next dot on the bottom row hasn't been placed yet and will
        //   likely change the lowest position of this region
        // - for all other groups, depending on the penalty no dots in those groups will be placed
        //   until at least another set of dots from the first group are placed
        // Thus, spending the time finding the lowest point now isn't worth it as it will likely be
        // wrong and need to immediately be recalculated.
        queue_region<false>(xi_1, xi_2, penalty);

        xi_1 = xi_2;
      }
    }

    // Repeatedly look for the unplaced region containing the lowest dot to insert and insert it
    while (!next_unplaced.empty()) {
      auto u = next_unplaced.top();
      next_unplaced.pop();

      const auto [y_new, xi_new, s_new] = min_region_y(u.xi_1, u.xi_2);
      if (y_new > u.y) {
        // unplaced region may no longer be the lowest region, put it back in the queue at its new
        // position
        u.y = y_new;
        next_unplaced.push(u);
      } else {
        // lowest dot in the unplaced region is still where we thought it was => this is still the
        // lowest region
        place_dot(*xi_new, y_new, s_new);

        if (u.xi_2 - u.xi_1 > narrow_split_size && *(u.xi_2 - 1_z) - *u.xi_1 <= narrow_binwidth) {
          // If an interval [xi_1, xi_2) has many unplaced dots and is narrow, it is expensive to
          // split the interval into separate unplaced regions in the queue, because whenever one
          // dot in that interval is placed we will tend to need to eject and re-calculate the
          // lowest height of all of the other unplaced regions in that interval. Instead, we remove
          // placed dots in that interval until it has a small number (<= narrow_split_size) dots
          // left, then go back to splitting it.
          const auto [xi_1_new, xi_2_new] = remove_gap(u.xi_1, xi_new, xi_new + 1_z, u.xi_2);
          queue_region(xi_1_new, xi_2_new, u.penalty);
        } else {
          // For wide regions or regions with a small number of unplaced points, we split the region
          // and queue both halves:
          // [xi_1, xi_2) \ {xi_new} == [xi_1, xi_new) U (xi_new, xi_2)
          queue_region(u.xi_1, xi_new, u.penalty);
          queue_region(xi_new + 1_z, u.xi_2, u.penalty);
        }
      }
    }

    return {std::move(out_x), std::move(out_y)};
  }
};
