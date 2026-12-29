#pragma once

#include "detail-EpsEquivalent.h"
#include "detail-math.h"
#include "detail-containers.h"

#include <algorithm>
#include <array>
#include <iterator>
#include <map>
#include <ranges>
#include <type_traits>
#include <utility>
#include <vector>

namespace ggdist::detail {

/// A frontier of placed dots on one side of the plot.
/// Efficiently stores dots along the top edge of a dotplot via `insert()` and supports searching
/// for dots in the frontier that intersect a new dot via `dot_ranges_intersecting()`. Compares
/// values using epsilon equivalence (via EpsEquivalent<double>).
///
/// The `Frontier` is split into `Top`s and `Branch`es. A `Top` is a single dot that is above all
/// other dots within 1 binwidth. Each `Top` has a left and right `Branch`, containing all dots
/// in the frontier that the top overlaps, or which is overlapped by a dot the top overlaps.
/// Branches are stored in increasing order of `y` height. Interior dots (which have no upper
/// portion exposed) may be dropped.
///
///
///                 tops[i].branch[REV].end() - 1╶╮   [■] -- tops[i]
///                 tops[i].branch[REV].begin()╶╌╮╎  ╔═╩═╗
///                                              ╎╰ (●) (●) ----- tops[i].branch[FWD].end() - 1
///                        tops[i - 1] -- [■]    ╎  ╱ ○ ○ ╲
///                                      ╔═╩═╗   ╎ ● ○ ○ ○ ●
///                                     (●) (●)  ╵╱ ○ ○ ○ ○ ╲
///               tops[i - 2] -- [■]    ╱ ○ ○ ╲  ● ○ ○ ○ ○ ○ ● -- tops[i].branch[FWD].begin()
///                             ╔═╩═╗  ● ○ ○ ○ ● ○ ○ ○ ○ ○ ○ ○ ╮
///                            (●) (●)╱  ○ ○ ○ ○ ○ ○ ○ ○ ○ ○ ○ ├╌ dots fully covered by a dot in
///                            ╱ ○ ○ ● ○ ○ ○ ○ ○ ○ ○ ○ ○ ○ ○ ○ │  the frontier are not guaranteed
///                           ●  ○ ○ ○ ○ ○ ○ ○ ○ ○ ○ ○ ○ ○ ○ ○ ╯  to be kept in a branch
class Frontier {
  // CONSTANTS -----------------------------------------------------------------------------------
  /// Comparison functor for std::greater{} (when FWD) or std::less{} (when REV).
  template<Direction d, typename T = EpsDouble>
  static constexpr auto greater_ = std::conditional_t<d == FWD, std::greater<T>, std::less<T>>{};

  // TYPES ---------------------------------------------------------------------------------------
  /// A placed dot.
  /// A dot that has been placed in a particular y location on one side of the plot.
  struct Dot {
    /// Normalized x position
    EpsDouble x;
    /// Normalized y position
    EpsDouble y;

    /// Order dots by their x value then by y value.
    friend constexpr auto operator<=>(const Dot& d1, const Dot& d2) noexcept {
      return std::tie(d1.x, d1.y) <=> std::tie(d2.x, d2.y);
    }
  };

  /// One branch of dots in the frontier in decreasing y order and either increasing or decreasing
  /// order of `x` (depending on if it is the `REV` or `FWD` branch of its top).
  using Branch = std::vector<Dot>;

  /// A dot in the frontier with no overlapping dots above it.
  struct Top {
    /// Location of the dot.
    Dot dot;
    /// Branches of dots along the frontier under this top dot to the right and left.
    /// Branches have the following invariants:
    ///  - They are sorted in increasing order of `y`.
    ///  - branch[FWD] is in decreasing order of `x`.
    ///  - branch[REV] is in increasing order of `x`.
    /// This ensures the last element of a branch is always the dot in that branch closest to the
    /// top (`dot`), and that growing a branch can be done efficiently by pushing the top `dot`
    /// onto the end of one of its branches.
    Branch branch[2];
  };

  /// Dots in the frontier with no overlapping dots above them.
  using Tops = std::map<EpsDouble, Top>;
  using TopIt = Tops::iterator;

  /// A range of Dots in the frontier, used when returning results
  using DotRange = std::ranges::subrange<std::reverse_iterator<Dot*>>;

  // FIELDS -----------------------------------------------------------------------------
 private:
  /// Dots along the top edge of the frontier ordered by their normalized x value.
  Tops tops = {};

  // PRIVATE METHODS -----------------------------------------------------------------------------
 private:
  /// Find the first dot at or above a dot with value `x` on a branch (in y order).
  /// @tparam d direction of the branch
  /// @param branch branch to search
  /// @param x normalized x value to search for
  /// @returns iterator to the first dot at or above `x`.
  template<Direction d>
  auto first_at_or_above(Branch& branch, const EpsDouble x) -> Branch::iterator {
    return std::ranges::lower_bound(branch, Dot{x, {d == REV ? -INF : INF}}, greater_<d, Dot>);
  }

  /// Steal a branch from an existing top to be added to a new top.
  /// Move a whole (or partial) branch from an existing top to create the branch in direction `d`
  /// for a new top added at position `x`. If `x` intersects the first top in direction `d` from
  /// `x`, then the new branch is taken from that top. Otherwise, we take a portion of the branch
  /// in direction `d` from the first top on the opposite side of `x`.
  ///
  /// May modify `atop[d]->branch[d]` or `atop[!d]->branch[d]`.
  /// @tparam d direction of the new branch
  /// @param atop tops adjacent to `x` (see `adjacent_tops(x)`).
  /// @param x normalized x position of dot being added to the frontier
  /// @returns the value of `.branch[d]` for a new top inserted at `x`.
  template<Direction d>
  Branch steal_branch(const std::array<Top*, 2>& atop, const EpsDouble x) {
    if (atop[d] && abs(atop[d]->dot.x - x) < 1_ed) {
      // steal the top + a whole branch on the same side of x
      //                                                 top (new)
      //      x  ------------------------------------->  [x]
      //      .                                           ╚═╗
      //      .[■] atop[d] -----------------------------> .(●) top.branch[d].end() - 1
      //      . ╚═╗                                       .  ╲
      //      .  (●) atop[d]->branch[d].end() - 1 -------->   ●
      //      .    ╲                                      .    ╲
      //      .     ●  ------------------------------------->   ●
      //      .      ╲                                    .      ╲
      //      .       ● atop[d]->branch[d].begin()  ---------->   ● top.branch[d].begin()
      atop[d]->branch[d].push_back(atop[d]->dot);
      // atop[d] will be deleted, so we can move the entire branch from it
      return std::move(atop[d]->branch[d]);
    } else if (atop[!d]) {
      // steal a portion of the branch from the top on the opposite side of x
      //
      //      x  ------------------------------------╮
      //      .                                      ╎
      // [■] atop[!d]                                ╎
      //  ╚═╗ .                                      ╎
      //   (●) atop[!d]->branch[d].end() - 1         ╎
      //     ╲.                                      ╎      top (new)
      //      ● first_doti_at_or_above_x             ╰--->  [x]
      //      .╲                                             ╚═╗
      //      . ● first_doti_at_or_above_x - 1  -----------> .(●) top.branch[d].end() - 1
      //      .  ╲                                           .  ╲
      //      .   ●  ---------------------------------------->   ●
      //      .    ╲                                         .    ╲
      //      .     ● atop[!d]->branch[d].begin()  ------------>   ● top.branch[d].begin()
      auto first_doti_at_or_above_x = first_at_or_above<d>(atop[!d]->branch[d], x);
      return split_before(atop[!d]->branch[d], first_doti_at_or_above_x);
    } else {
      return {};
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
  auto would_be_lowest(const Top& top, const EpsDouble x, const EpsDouble y) -> bool {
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

  /// Try to add a negative `y` value to the bottom of the frontier under one branch
  /// @tparam d direction of the top in `atop` to try
  /// @param atop tops adjacent to `x` (see `adjacent_tops(x)`).
  /// @param x normalized x position of dot to add to the frontier
  /// @param y normalized y position of dot to add to the frontier
  /// @returns One of:
  ///  - `true` if the dot was added to the end of `atop[d]->branch[!d]` or if it is covered by
  ///     existing dots in `atop[d]` (so does not need to be added).
  ///  - `false` if the dot was not added / is not covered by `atop[d]`.
  template<Direction d>
  auto try_insert_bottom(const std::array<Top*, 2>& atop, const EpsDouble x, const EpsDouble y) {
    if (!atop[d]) return false;
    if (would_be_lowest<!d>(*atop[d], x, y)) emplace_lowest<!d>(*atop[d], x, y);
    return true;
  }

  /// Try to add a negative `y` value to the bottom of the frontier
  /// @param atop tops adjacent to `x` (see `adjacent_tops(x)`).
  /// @param x normalized x position of dot to add to the frontier
  /// @param y normalized y position of dot to add to the frontier
  /// @returns One of:
  ///  - `true` if the dot was added to the end of an existing branch in the frontier
  ///    or if it is covered by existing dots (so does not need to be added).
  ///  - `false` if the dot was not added and needs to be added as a top dot.
  auto try_insert_bottom(const std::array<Top*, 2>& atop, const EpsDouble x, const EpsDouble y)
    -> bool {
    if (atop[FWD] && atop[REV]) {
      if (would_be_lowest<FWD>(*atop[REV], x, y) && would_be_lowest<REV>(*atop[FWD], x, y)) {
        emplace_lowest<FWD>(*atop[REV], x, y);
      }
      return true;
    } else {
      return try_insert_bottom<REV>(atop, x, y) || try_insert_bottom<FWD>(atop, x, y);
    }
  }

  /// Get the (at most 2) tops in the frontier that are at or immediately adjacent to `x`
  /// @param x normalized x value
  /// @returns array with `[FWD]` and `[REV]` entries giving iterators to the next and previous
  /// tops. If a top has value equal to `x`, it is returned as the first entry (`[FWD]`).
  auto adjacent_tops(const EpsDouble x) -> std::array<TopIt, 2> {
    const auto topi_fwd = tops.lower_bound(x);
    if (
      tops.empty() || (topi_fwd != tops.end() && topi_fwd->first == x) || topi_fwd == tops.begin()
    ) {
      return {topi_fwd, tops.end()};
    } else {
      return {topi_fwd, std::prev(topi_fwd)};
    }
  }

  /// Transform top iterators into pointers
  auto as_pointers(std::array<TopIt, 2> topis) -> std::array<Top*, 2> {
    return {
      topis[FWD] == tops.end() ? nullptr : &topis[FWD]->second,
      topis[REV] == tops.end() ? nullptr : &topis[REV]->second,
    };
  }

  /// Get a std::ranges::range containing a dot
  /// @param dot a Dot
  /// @returns range containing `dot`
  auto as_range(Dot& dot) -> DotRange {
    return {std::reverse_iterator{&dot + 1}, std::reverse_iterator{&dot}};
  }

  /// Get a std::ranges::range containing the dot at this top
  /// @param top pointer to a Top
  /// @returns range containing the top pointed to by `top`, if there is one (or an empty range).
  auto as_range(Top* const top) -> DotRange {
    if (!top) return {};
    return as_range(top->dot);
  }

  /// Get a std::ranges::range representing all dots in a branch at or above `x` (in `y` order)
  /// @tparam d Direction of the branch
  /// @param topi iterator to a Top
  /// @param x normalized x value to search for
  /// @returns possibly-empty range starting at the first dot at or above `x` in `top->branch[d]`
  template<Direction d>
  auto branch_dots_at_or_above(Top* const top, const EpsDouble x) -> DotRange {
    if (!top) return {};
    return {
      std::reverse_iterator{&*first_at_or_above<d>(top->branch[d], x)},
      std::reverse_iterator{&*top->branch[d].begin()}
    };
  }

  // PUBLIC METHODS -----------------------------------------------------------------------------
 public:
  /// Add a dot to the frontier.
  /// Adds the dot `{x, y}` to the frontier.
  /// @param x normalized x position of dot to add to the frontier
  /// @param y normalized y position of dot to add to the frontier
  void insert(const EpsDouble x, const EpsDouble y) {
    if (tops.empty()) {
      tops.emplace(x, Top{Dot{x, y}, {}});
      return;
    }

    const auto atop_it = adjacent_tops(x);
    const auto atop = as_pointers(atop_it);

    // check to see if we landed exactly on this x, because we can replace it and exit quickly
    if (atop[FWD] && atop[FWD]->dot.x == x) {
      atop[FWD]->dot.y = std::max(atop[FWD]->dot.y, y);
      return;
    }

    // if y is negative we are inserting a value from the other side, so we first need
    // to check if it should be at the bottom of a branch instead of being a new top
    if (y < 0_ed && try_insert_bottom(atop, x, y)) return;

    // insert the new dot along the top of the frontier
    tops.emplace_hint(
      atop_it[FWD], x, Top{Dot{x, y}, {steal_branch<FWD>(atop, x), steal_branch<REV>(atop, x)}}
    );

    // remove tops that are now underneath this new top
    for (const auto d : {FWD, REV}) {
      if (atop[d] && abs(atop[d]->dot.x - x) < 1_ed) tops.erase(atop_it[d]);
    }
  }

  /// Find all ranges in the frontier containing dots that intersect with `x`
  /// A dot `d` intersects with `x` if `x - 1 < d.x < x + 1`.
  /// @param x normalized `x` value
  /// @returns An array of four (possibly empty) ranges. All non-empty ranges in the result
  /// have these properties:
  ///  - Within a range, all dots in a range that intersect `x` appear first and are ordered before
  ///    all dots that do not intersect `x`.
  ///  - All dots in a range are in decreasing order of `y`.
  /// This allows for quick exits upon encountering a dot that doesn't intersect `x` or one that
  /// falls too low to produce a higher placement position.
  auto dot_ranges_intersecting(const EpsDouble x) -> std::array<DotRange, 4> {
    const auto atop = as_pointers(adjacent_tops(x));
    if (atop[FWD] && atop[FWD]->dot.x == x) {
      // if we landed exactly on the requested x, we don't need to search
      return {as_range(atop[FWD]->dot), {}, {}, {}};
    } else {
      return {
        as_range(atop[REV]),
        as_range(atop[FWD]),
        branch_dots_at_or_above<FWD>(atop[REV], x - 1_ed),
        branch_dots_at_or_above<REV>(atop[FWD], x + 1_ed)
      };
    }
  }
};

}  // namespace ggdist::layout::swarm
