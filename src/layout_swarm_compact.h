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
#include <utility>
#include <vector>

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
    using Branch = std::vector<Dot>;

    /// A dot in the frontier with no overlapping dots above it.
    struct Top {
      Dot dot;
      /// Branches of dots along the frontier under this top dot to the right and left.
      /// Branches have the following invariants:
      ///  - They are sorted in increasing order of `y`.
      ///  - branch[FWD] is in decreasing order of `x`.
      ///  - branch[REV] is in increasing order of `x`.
      /// This ensures the last element of a branch is always the dot in that branch closest to the
      /// top (`dot`), and that growing a branch can be done efficiently by pushing the top `dot`
      /// onto the end of a branch.
      Branch branch[2];
    };

    /// Dots in the frontier with no overlapping dots above them.
    using Tops = std::map<double, Top>;
    using TopIt = typename Tops::iterator;

    /// Dots along the top edge of the frontier ordered by their normalized x value.
    Tops tops;

   public:
    /// Find the first dot at or above a dot with value `x` on a branch (in y order).
    /// @tparam d direction of the branch
    /// @param branch branch to search
    /// @param x normalized x value to search for
    /// @returns iterator to the first dot at or above `x`.
    template<Direction d>
    auto first_at_or_above(Branch& branch, const double x) -> typename Branch::iterator {
      return std::lower_bound(
        branch.begin(), branch.end(), Dot{x, negate_if<d == REV>(INF)}, greater_<d, Dot>
      );
    }

    /// Steal a branch from an existing top to be added to a new top.
    /// Move a whole (or partial) branch from an existing top to create the branch in direction `d`
    /// for a new top added at position `x`. If `x` intersects the first top in direction `d` from
    /// `x`, then the new branch is taken from that top. Otherwise, we take a portion of the branch
    /// in direction `d` from the first top on the opposite side of `x`.
    ///
    /// May modify `topis[d]->second.branch[d]` or `topis[!d]->second.branch[d]`.
    /// @tparam d direction of the new branch
    /// @param topis tops adjacent to `x` (result of `adjacent_tops(x)`).
    /// @param x normalized x position of dot being added to the frontier
    /// @returns the value of `.branch[d]` for a new top inserted at `x`.
    template<Direction d>
    Branch steal_branch(const std::array<TopIt, 2>& topis, const double x) {
      if (topis[d] == tops.end()) {
        return {};
      } else if (std::abs(topis[d]->first - x) < 1.0) {
        // steal the top + a whole branch on the same side of x
        //                                                 top (new)
        //      x  ------------------------------------->  [x]
        //      .                                           ╚═╗
        //      .[■] next_top ----------------------------> .(○) top.branch[d].end() - 1
        //      . ╚═╗                                       .  ╲
        //      .  (○) next_top.branch[d].end() - 1 -------->   ○
        //      .    ╲                                      .    ╲
        //      .     ○  ------------------------------------->   ○
        //      .      ╲                                    .      ╲
        //      .       ● next_top.branch[d].begin()  ---------->   ● top.branch[d].begin()
        auto& next_top = topis[d]->second;
        next_top.branch[d].push_back(next_top.dot);
        // next_top will be deleted, so we can move the entire branch from it
        return std::move(next_top.branch[d]);
      } else if (topis[!d] == tops.end()) {
        return {};
      } else {
        // steal a portion of the branch from the top on the opposite side of x
        //
        //      x  ------------------------------------╮
        //      .                                      ╎
        // [■] prev_top                                ╎
        //  ╚═╗ .                                      ╎
        //   (○) prev_top.branch[d].end() - 1          ╎
        //     ╲.                                      ╎      top (new)
        //      ○ first_doti_at_or_above_x             ╰--->  [x]
        //      .╲                                             ╚═╗
        //      . ○ first_doti_at_or_above_x - 1  -----------> .(○) top.branch[d].end() - 1
        //      .  ╲                                           .  ╲
        //      .   ○  ---------------------------------------->   ○
        //      .    ╲                                         .    ╲
        //      .     ● prev_top.branch[d].begin()  ------------->   ● top.branch[d].begin()
        auto& prev_top = topis[!d]->second;
        auto first_doti_at_or_above_x = first_at_or_above<d>(prev_top.branch[d], x);
        return split_before(prev_top.branch[d], first_doti_at_or_above_x);
      }
    }

    /// Get the lowest dot in a given direction from a top
    /// @tparam d direction of the branch from `top`
    /// @param top top containing the branch
    /// @returns either the lowest dot in `top.branch[d]` or the top dot (if that branch is empty).
    template<Direction d>
    auto lowest(const Top& top) -> const Dot& {
      return top.branch[d].empty() ? top.dot : top.branch[d].front();
    }

    /// Would a given x and y be the lowest dot on a branch if inserted?
    /// @tparam d direction of the branch from `top`
    /// @param top top adjacent to `x` to check the branch of
    /// @param x normalized x position of dot to check
    /// @param y normalized y position of dot to check
    /// @returns `true` if the dot can be inserted at the beginning of this branch and it would be
    /// the lowest (in `y`) and correctly ordered (in `x` and `y`).
    template<Direction d>
    auto would_be_lowest(const Top& top, const double x, const double y) -> bool {
      const auto& lowest_dot = lowest<d>(top);
      return greater_<d>(x, lowest_dot.x) && lowest_dot.y > y;
    }

    /// Insert a new lowest dot into a branch
    /// NOTE: This operation inserts at the beggining of the branch's vector, which is inefficient
    /// if the vector is long. However, as this is only used by `try_insert_bottom()`, which is only
    /// used early in the construction of a frontier for a swarm with dots placed on both sides, the
    /// branches it is used on should always be short.
    /// @tparam d direction of the branch to insert into
    /// @param top top containing the branch
    /// @param args arguments to create the `Dot`.
    template<Direction d, typename... Args>
    void emplace_lowest(Top& top, Args&&... args) {
      top.branch[d].emplace(top.branch[d].begin(), std::forward<Args>(args)...);
    }

    /// Try to add a negative `y` value to the bottom of the frontier
    /// @param topis tops adjacent to `x` (result of `adjacent_tops(x)`).
    /// @param x normalized x position of dot to add to the frontier
    /// @param y normalized y position of dot to add to the frontier
    /// @returns One of:
    ///  - `true` if the dot was added to the end of an existing branch in the frontier
    ///    or if it is covered by existing dots (so does not need to be added).
    ///  - `false` if the dot was not added and needs to be added as a top dot.
    auto try_insert_bottom(const std::array<TopIt, 2>& topis, const double x, const double y)
      -> bool {
      if (topis[FWD] == tops.end() && topis[REV] == tops.end()) {
        return false;
      } else if (topis[FWD] == tops.end()) {
        auto& prev_top = topis[REV]->second;
        if (would_be_lowest<FWD>(prev_top, x, y)) {
          emplace_lowest<FWD>(prev_top, Dot{x, y});
        }
      } else if (topis[REV] == tops.end()) {
        auto& next_top = topis[FWD]->second;
        if (would_be_lowest<REV>(next_top, x, y)) {
          emplace_lowest<REV>(next_top, Dot{x, y});
        }
      } else {
        auto& prev_top = topis[REV]->second;
        auto& next_top = topis[FWD]->second;
        if (would_be_lowest<FWD>(prev_top, x, y) && would_be_lowest<REV>(next_top, x, y)) {
          emplace_lowest<FWD>(prev_top, Dot{x, y});
        }
      }
      return true;
    }

    /// Add a dot to the frontier.
    /// Adds the dot `{x, y}` to the frontier.
    /// @param x normalized x position of dot to add to the frontier
    /// @param y normalized y position of dot to add to the frontier
    void insert(const double x, const double y) {
      if (tops.empty()) {
        tops.emplace(x, Top{Dot{x, y}, {}});
        return;
      }

      const auto topis = adjacent_tops(x);

      // check to see if we landed exactly on this x, because we can replace it and exit quickly
      if (topis[FWD] != tops.end() && topis[FWD]->first == x) {
        topis[FWD]->second.dot.y = std::max(topis[FWD]->second.dot.y, y);
        return;
      }

      // if y is negative we are inserting a value from the other side, so we first need
      // to check if it should be at the bottom of a branch instead of being a new top
      if (y < 0.0 && try_insert_bottom(topis, x, y)) return;

      // insert the new dot along the top of the frontier
      tops.emplace_hint(
        topis[FWD], x, Top{Dot{x, y}, {steal_branch<FWD>(topis, x), steal_branch<REV>(topis, x)}}
      );

      // remove tops that are now underneath this new top
      for (const auto d : {FWD, REV}) {
        if (topis[d] != tops.end() && std::abs(topis[d]->first - x) < 1.0) {
          tops.erase(topis[d]);
        }
      }
    }

    /// Get the (at most 2) tops in the frontier that are at or immediately adjacent to `x`
    /// @param x normalized x value
    /// @returns array with `[FWD]` and `[REV]` entries giving the next and previous tops. If
    /// a top has value equal to `x`, it is returned as the first entry (`[FWD]`).
    auto adjacent_tops(const double x) -> std::array<TopIt, 2> {
      const auto topi_fwd = tops.lower_bound(x);
      if (
        tops.empty() || (topi_fwd != tops.end() && topi_fwd->first == x) || topi_fwd == tops.begin()
      ) {
        return {topi_fwd, tops.end()};
      } else {
        return {topi_fwd, std::prev(topi_fwd)};
      }
    }

    /// Get a slice containing a dot
    /// @param dot a dot
    /// @returns slice containing `dot`
    auto as_slice(Dot& dot) -> Slice<std::reverse_iterator<Dot*>> {
      return {std::reverse_iterator{&dot + 1}, std::reverse_iterator{&dot}};
    }

    /// Get a slice containing the dot at this top
    /// @param topi iterator to a top
    /// @returns slice containing the top pointed to by `topi`, if there is one.
    auto as_slice(const TopIt topi) -> Slice<std::reverse_iterator<Dot*>> {
      if (topi != tops.end()) {
        return as_slice(topi->second.dot);
      } else {
        return {};
      }
    }

    /// Get a slice of a branch containing dots at or above `x`
    /// @tparam d direction of the branch
    /// @param topi iterator to a top
    /// @param x normalized x value to slice at or above
    /// @returns possibly-empty slice starting at the first dot at or above `x` in `branch[d]` of
    /// the top at `topi`.
    template<Direction d>
    auto slice_branch(const TopIt topi, const double x) -> Slice<std::reverse_iterator<Dot*>> {
      if (topi != tops.end()) {
        auto& branch = topi->second.branch[d];
        return {
          std::reverse_iterator{&*first_at_or_above<d>(branch, x)},
          std::reverse_iterator{&branch.front()}
        };
      } else {
        return {};
      }
    }

    /// Find all slices in the frontier containing dots that intersect with `x`
    /// A dot `d` intersects with `x` if `x - 1.0 < d.x < x + 1.0`.
    /// @param x normalized `x` value
    /// @returns An array of four (possibly empty) slices. All non-empty slices in the array have
    /// these properties:
    ///  - All dots in the slice that intersect `x` appear first and are ordered before all dots
    ///    that do not intersect `x`.
    ///  - The slice is in decreasing order of `y`.
    /// This allows for quick exits upon encountering a dot that doesn't intersect `x` or one that
    /// falls too low to produce a higher placement position.
    auto slices_intersecting(const double x) -> std::array<Slice<std::reverse_iterator<Dot*>>, 4> {
      const auto topis = adjacent_tops(x);
      if (topis[FWD] != tops.end() && topis[FWD]->first == x) {
        // if we landed exactly on the requested x, we don't need to search
        return {as_slice(topis[FWD]->second.dot), {}, {}, {}};
      } else {
        return {
          as_slice(topis[REV]),
          as_slice(topis[FWD]),
          slice_branch<FWD>(topis[REV], x - 1.0),
          slice_branch<REV>(topis[FWD], x + 1.0)
        };
      }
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
        if (existing_dot.y < y - 1.0) break;  // all further dots in this slice are too low

        const auto x_distance = std::abs(x - existing_dot.x);
        if (x_distance >= 1.0) break;  // all further dots in this slice do not intersect x

        const auto new_y = std::sqrt(1.0 - sq(x_distance)) + existing_dot.y;
        if (new_y > y) y = new_y;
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
      next_unplaced.emplace(Unplaced{xi_1, xi_2, y, penalty});
    } else {
      next_unplaced.emplace(Unplaced{xi_1, xi_2, 0.0, penalty});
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
  /// @returns `{x, y}` The x and y positions of placed dots.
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
