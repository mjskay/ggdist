#pragma once

#include "util.h"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <functional>
#include <iterator>
#include <map>
#include <queue>
#include <tuple>
#include <type_traits>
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
    friend constexpr auto operator>(const Dot& d1, const Dot& d2) noexcept -> bool {
      return std::tie(d1.x, d1.y) > std::tie(d2.x, d2.y);
    }
  };

  /// Frontier of placed dots on one side of the plot.
  struct Frontier {
   private:
    /// One branch of dots in the frontier in the same x direction and in decreasing y order.
    using Branch = std::deque<Dot>;
    using BranchI = typename Branch::iterator;

    /// Direction of iteration.
    enum Direction : bool {
      FWD = false,
      REV = true
    };
    constexpr friend auto operator!(const Direction direction) -> Direction {
      return static_cast<Direction>(!static_cast<bool>(direction));
    };

    /// A dot in the frontier with no overlapping dots above it.
    struct Top {
      Dot dot;
      /// Branches of dots under this dot to the right and left
      Branch branch[2];

      Top(const double x, const double y)
        : dot{x, y} {};
      auto back(const Direction d) -> Dot& {
        return branch[d].empty() ? dot : branch[d].back();
      }
    };

    /// Dots in the frontier with no overlapping dots above them.
    using Tops = std::map<double, Top>;
    using TopI = typename Tops::iterator;

    /// Dots along the top edge of the frontier ordered by their normalized x value.
    Tops tops;

   public:
    class iterator {
     private:
      bool on_branch = false;
      TopI topi;
      BranchI branchi;

     public:
      using iterator_category = std::forward_iterator_tag;
      using value_type = Dot;
      using difference_type = std::common_type_t<typename TopI::difference_type, typename BranchI::difference_type>;
      using pointer = Dot*;
      using reference = Dot&;

      iterator() = default;
      iterator(const bool on_branch, const TopI topi, const BranchI branchi)
        : on_branch{on_branch}, topi{topi}, branchi{branchi} {};

      explicit operator TopI() const {
        return topi;
      }
      explicit operator BranchI() const {
        return branchi;
      }
      auto at_top() const -> bool {
        return !on_branch;
      }
      auto operator*() const -> reference {
        return on_branch ? *branchi : topi->second.dot;
      }
      auto operator->() const -> pointer {
        return &*(*this);
      }
      auto operator++() -> iterator& {
        if (on_branch) {
          ++branchi;
        } else {
          on_branch = true;
        }
        return *this;
      }
      auto operator++(int) -> iterator {
        iterator tmp = *this;
        ++(*this);
        return tmp;
      }
      friend auto operator==(const iterator& x, const iterator& y) -> bool {
        return std::tie(x.on_branch, x.topi, x.branchi) == std::tie(y.on_branch, y.topi, y.branchi);
      }
      friend auto operator!=(const iterator& x, const iterator& y) -> bool {
        return !(x == y);
      }
    };

    auto begin(const TopI topi, const Direction d) -> iterator {
      return {false, topi, topi->second.branch[d].begin()};
    }

    const BranchI end_branchi = Branch{}.end();

    auto end(const TopI topi, const Direction d) -> iterator {
      if (topi == tops.end()) {
        return {true, topi, end_branchi};
      } else {
        return {true, topi, topi->second.branch[d].end()};
      }
    }
    auto end(const Direction d) -> iterator {
      return end(tops.end(), d);
    }

    auto upper_bound(const TopI topi, const Direction d, const double x) -> iterator {
      if (topi == tops.end()) return end(topi, d);

      auto& branch = topi->second.branch[d];
      switch (d) {
        case FWD:
          return {
            topi->first <= x,
            topi,
            std::upper_bound(branch.begin(), branch.end(), Dot{x, INF})
          };
        case REV:
          return {
            topi->first >= x,
            topi,
            std::upper_bound(branch.begin(), branch.end(), Dot{x, -INF}, std::greater{})
          };
      }
    }
    auto upper_bound(const TopI topi, const Direction d, const double x, const double distance) -> iterator {
      return upper_bound(topi, d, x + (d == FWD ? distance : -distance));
    }

    /// Add a dot to the frontier.
    /// Adds the dot `{x, y}` to the frontier.
    /// @param x normalized x position of dot to add to the frontier
    /// @param y normalized y position of dot to add to the frontier
    void insert(const double x, const double y) {
      if (tops.empty()) {
        tops.emplace(x, Top{x, y});
        return;
      }

      const auto topis = tops_intersecting(x);

      // check to see if we landed exactly on this x, because we can replace it and exit quickly
      if (topis[FWD] != tops.end() && topis[FWD]->first == x) {
        topis[FWD]->second.dot.y = std::max(topis[FWD]->second.dot.y, y);
        return;
      }

      // if y is negative we are inserting a non-top value from the other side, so we first need
      // to check if it should be on a branch instead of being a new top
      if (y < 0.0) {
        if (topis[FWD] != tops.end() && topis[REV] != tops.end()) {
          const auto& next = topis[FWD]->second.back(REV);
          const auto& prev = topis[REV]->second.back(FWD);
          if (prev.x < x && x < next.x && prev.y > y && next.y > y) {
            topis[REV]->second.branch[FWD].emplace_back(x, y);
          }
          return;
        } else if (topis[FWD] != tops.end()) {
          const auto& next = topis[FWD]->second.back(REV);
          if (next.x > x && next.y > y) {
            topis[FWD]->second.branch[REV].emplace_back(x, y);
          }
          return;
        } else if (topis[REV] != tops.end()) {
          const auto& prev = topis[REV]->second.back(FWD);
          if (prev.x < x && prev.y > y) {
            topis[REV]->second.branch[FWD].emplace_back(x, y);
          }
          return;
        }
      }

      // insert the new dot along the top of the frontier
      auto& top = tops.emplace_hint(topis[FWD], x, Top{x, y})->second;

      // grab whole branches from neighboring top dots if possible (since this is fast)
      double branch_ys[2] = {-INF, -INF};
      for (const auto d : {FWD, REV}) {
        if (topis[d] == tops.end()) continue;
        if (std::abs(topis[d]->first - x) > 1.0) continue;

        auto& top_d = topis[d]->second;

        // steal the portion of the branch going the same way
        //  top                                         top
        //   x                                           x
        //                                                ╲
        //     x top_d                                     o top.branch[d].begin()
        //      ╲                                           ╲
        //       o top_d.branch[d].begin() ==============>   o
        //        ╲                                           ╲
        //         o                         ==============>   o
        //          ╲                                           ╲
        //          ( ) top_d.branch[d].end()  ==============>  ( ) top.branch[d].end()
        std::swap(top.branch[d], top_d.branch[d]);
        top.branch[d].push_front(top_d.dot);

        branch_ys[d] = top_d.dot.y;
      }

      // grab branches going in the opposite direction (under the new dot) only if they are higher
      // than the branch we already took (or we didn't take a branch yet)
      // TODO: maybe don't need this?
      for (const auto d : {FWD, REV}) {
        if (topis[d] == tops.end()) continue;

        auto& top_d = topis[d]->second;
        const auto branchi_notd_0 = BranchI{upper_bound(topis[d], !d, x)};
        const auto branchi_notd_n = top_d.branch[!d].end();

        if (branchi_notd_0 == branchi_notd_n) continue;
        if (branchi_notd_0->y <= branch_ys[!d]) continue;

        // steal the portion of the branch going the other way
        //       top
        //        x
        //
        //          x top_d
        //         ╱                                         top
        //        o top_d.branch[!d].begin()                  x
        //       ╱                                           ╱
        //      o branchi_notd_0   =====================>   o top.branch[!d].begin()
        //     ╱ (first on other side of x)                ╱
        //    o                  =====================>   o
        //   ╱                                           ╱
        // ( ) branchi_notd_n  =====================>  ( ) top.branch[!d].end()
        top.branch[!d].clear();
        top.branch[!d].insert(
          top.branch[!d].end(),
          std::make_move_iterator(branchi_notd_0),
          std::make_move_iterator(branchi_notd_n)
        );
        top_d.branch[!d].erase(branchi_notd_0, branchi_notd_n);
      }

      // remove tops that are now underneath this new top
      for (const auto d : {FWD, REV}) {
        if (topis[d] == tops.end()) continue;
        if (std::abs(topis[d]->first - x) > 1.0) continue;

        tops.erase(topis[d]);
      }
    }

    /// Find all tops in the frontier that might intersect (or have children that intersect) `x`
    auto tops_intersecting(const double x) -> std::array<TopI, 2> {
      auto topis = std::array<TopI, 2>{{tops.lower_bound(x), tops.end()}};

      if (tops.empty()) return topis;
      if (topis[FWD] != tops.end() && topis[FWD]->first == x) return topis;
      if (topis[FWD] != tops.begin()) topis[REV] = std::prev(topis[FWD]);

      return topis;
    }

    /// Find all slices in the frontier that might intersect with `x`
    auto slices_intersecting(const double x) -> std::array<Slice<iterator>, 2> {
      auto slices = std::array<Slice<iterator>, 2>{{
        {end(REV), end(REV)},
        {end(FWD), end(FWD)}
      }};

      auto topis = tops_intersecting(x);

      // if we landed exactly on the requested x, we don't need to search more
      if (topis[FWD] != tops.end() && topis[FWD]->first == x) {
        const auto it = begin(topis[FWD], FWD);
        slices[FWD] = {it, std::next(it)};
        return slices;
      }

      for (const auto d : {FWD, REV}) {
        if (topis[d] == tops.end()) continue;
        slices[d] = {upper_bound(topis[d], !d, x, -1.0), end(topis[d], !d)};
      }

      return slices;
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

    for (const auto& intersection : frontier[s].slices_intersecting(x)) {
      for (const auto& existing_dot : intersection) {
        const auto x_distance = std::abs(x - existing_dot.x);
        if (x_distance >= 1.0) break;  // all further dots must be out of range

        const auto new_y = std::sqrt(1.0 - sq(x_distance)) + existing_dot.y;
        if (new_y > y) y = new_y;
        if (new_y < y - 1.0) break;    // all further dots must be too low
      }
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
