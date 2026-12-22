#pragma once

#include "detail-EpsEquivalent.h"
#include "detail-Side.h"
#include "detail-containers.h"
#include "detail-literals.h"
#include "detail-math.h"

#include <algorithm>
#include <array>
#include <cmath>
#include <deque>
#include <functional>
#include <iterator>
#include <set>
#include <utility>
#include <vector>

namespace ggdist::layout::swarm {

using namespace detail::literals;

/// Stratified variation of compact swarm layout
///
/// Alternative to compact swarm layout that places dots in alternating left/right sweeps along grid
/// lines, greedily placing the next-closest placeable dot (in x position) to the most
/// recently-placed dot in the same row.
///
/// The distance between grid lines (`row_height`) is `ysize/strata`, where `strata` is a positive
/// integer. During placement, already-placed values in each row are stored in a set to allow
/// efficient searching for collisions within a row.
/// @tparam Doubles Input and output datatype for vectors of `double`s. Must be a contiguous
/// container (in the STL sense) of `double`s and must have a constructor that takes a single
/// integer and yields a container of that size. Examples include `std::vector<double>` and
/// `Rcpp::NumericVector`.
template<std::ranges::contiguous_range Doubles> requires std::constructible_from<Doubles, int>
class StratifiedSwarm {
  // CONSTANTS -----------------------------------------------------------------------------------
  static constexpr auto INF = detail::INF;
  static constexpr auto FWD = detail::FWD;
  static constexpr auto REV = detail::REV;
  static constexpr auto TOP = detail::TOP;
  static constexpr auto BTM = detail::BTM;

  // TYPES ---------------------------------------------------------------------------------------
  using Direction = detail::Direction;
  using EpsDouble = detail::EpsDouble;
  using Side = detail::Side;
  /// A single row of placed dots
  using Row = std::set<EpsDouble>;
  /// Rows of placed dots
  using Rows = std::deque<Row>;
  /// Iterator to a single row
  using RowIt = Rows::iterator;

  // CONSTRUCTORS --------------------------------------------------------------------------------
 public:
  /// Initialize the stratified swarm algorithm.
  StratifiedSwarm(
    const std::vector<Doubles>& xs_list,
    const double xsize,
    const double ysize,
    const int signed_side,
    const std::ptrdiff_t strata,
    std::invocable auto&& check_interrupt = []() {}
  )
    : xs_list{xs_list},
      xsize{xsize},
      ysize{ysize},
      both{signed_side == 0},
      side{Side::from_signed(signed_side)},
      strata{strata},
      check_interrupt{std::forward<decltype(check_interrupt)>(check_interrupt)} {};

  // FIELDS --------------------------------------------------------------------------------------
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
  /// Number of rows in the grid in a distance of 1 `ysize`.
  const std::ptrdiff_t strata;
  /// Callback used to check for interrupts during processing
  const std::function<void()> check_interrupt;

  // Outputs
  /// Total number of dots
  const std::ptrdiff_t n = detail::sum_sizes(xs_list);
  /// Unnormalized x values.
  Doubles out_x_vec = Doubles(n);
  /// Unnormalized y values.
  Doubles out_y_vec = Doubles(n);
  /// C array backing `out_x_vec`
  double* const out_x_arr = out_x_vec.begin();
  /// C array backing `out_y_vec`
  double* const out_y_arr = out_y_vec.begin();

  /// Index of the next-to-be-placed value in out_x_vec / out_y_vec
  std::ptrdiff_t i = 0_z;

  /// 1 / number of strata per dot height
  const EpsDouble one_over_strata = 1_ed / strata;

  /// Signed row (stratum) height
  /// Height of a single fractional row (ysize / strata) times the direction of plotting.
  /// Positive if `side == TOP`, negative if `side == BTM`.
  const EpsDouble row_height = ysize * one_over_strata * side.sign();

  /// Normalized x positions of unplaced dots in the group we are currently placing
  /// Input x values are divided by `xsize` prior to running the placement algorithm to simplify
  /// distance calculations.
  std::deque<EpsDouble> unplaced = {};

  /// Rows of dots
  /// Contains the normalized x position of each placed dot in each row.
  Rows rows = {{}};

  /// Origin row.
  /// Iterator to the origin row in `rows` (i.e. the row at the axis).
  /// - When `both == false`, this is the base row of the plot (`rows.begin()`).
  /// - When `both == true`, the is the middle row (`rows.begin() + floor(rows.size() / 2)`).
  RowIt origin_rowi = rows.begin();

  /// Current row number.
  /// Distance from `origin_rowi` to the current row.
  /// - When `both == false`, this is also the index of the current row in `rows`.
  /// - When `both == true`, there are two current rows: `origin_rowi + current_row_num` and
  ///   `origin_rowi - current_row_num`.
  std::ptrdiff_t row_num = 0_z;

  // PRIVATE METHODS -----------------------------------------------------------------------------
 private:
  /// Attempt to place a dot in a target row
  /// @tparam d placement direction within the row
  /// @param x normalized x position of dot to attempt to place
  /// @param rowi iterator to target row in `rows` to attempt to place `x` in
  /// @param min_next_x output parameter giving the next closest x position
  /// that a dot could be placed at in this row after `x` is placed
  /// @returns `true` if the dot was placed successfully
  template<Direction d>
  auto try_place_dot(const EpsDouble x, const RowIt target_rowi, EpsDouble& min_next_x) -> bool {
    auto x_insert_loc = target_rowi->end();

    // check +/- (strata - 1) rows from the target row to see if the dot overlaps an existing dot
    const auto test_rowi_lo = target_rowi - std::min(strata - 1_z, target_rowi - rows.begin());
    const auto test_rowi_hi = target_rowi + std::min(strata, rows.end() - target_rowi);
    for (auto test_rowi = test_rowi_lo; test_rowi != test_rowi_hi; ++test_rowi) {
      if (test_rowi->empty()) continue;

      const auto rows_from_target = std::abs(test_rowi - target_rowi);
      const auto y_offset = rows_from_target * one_over_strata;
      const auto x_distance = detail::sqrt(1_ed - detail::sq(y_offset));

      auto next_xi = test_rowi->upper_bound(x);
      if (next_xi != test_rowi->end()) {
        const auto next_x = *next_xi;
        if (x + x_distance > next_x) {
          // overlap => can't place dot here
          min_next_x = next_x + (d == REV ? -x_distance : x_distance);
          return false;
        }
      }
      if (next_xi != test_rowi->begin()) {
        const auto prev_x = *std::prev(next_xi);
        if (x - x_distance < prev_x) {
          // overlap => can't place dot here
          min_next_x = prev_x + (d == REV ? -x_distance : x_distance);
          return false;
        }
      }

      // if the test row is the target row we save x_insert_loc so we can give a hint to
      // speed up the call to target_rowi->insert() below
      if (rows_from_target == 0) x_insert_loc = next_xi;
    }

    // Place dot
    target_rowi->insert(x_insert_loc, x);
    min_next_x = x + (d == REV ? -1_ed : 1_ed);
    out_x_arr[i] = double{x} * xsize;
    out_y_arr[i] = double{(target_rowi - origin_rowi) * row_height};
    ++i;

    if (i % 1024_z == 0_z) check_interrupt();
    return true;
  }

  /// Advance to the next row (and ensure it exists)
  /// Increments `row_num` by `1` and updates `origin_rowi`, adding any new rows if necessary.
  void advance_row() {
    ++row_num;
    if (origin_rowi + row_num == rows.end()) {
      rows.emplace_back();
      origin_rowi = rows.begin();
      if (both) {
        rows.emplace_front();
        origin_rowi = rows.begin() + rows.size() / 2;
      }
    }
  }

  /// Attempt to place dots in the current row
  /// @tparam d placement direction within the row
  /// @returns `true` if `unplaced` still has dots to place and `false` otherwise.
  template<Direction d>
  auto place_row() -> bool {
    if (unplaced.empty()) return false;

    constexpr auto min_x = EpsDouble{d == FWD ? -INF : INF};
    auto min_next_x = std::array{min_x, min_x};
    auto row_offset = std::array{row_num, -row_num};

    const auto place_both = both && row_num > 0;  // center (origin) row only placed once
    // when place_both is true, we alternate trying the top or bottom first to balance placement
    // when place_both is false, the value of `s` is arbitrary, so `false` (=> TOP) is fine
    auto s = Side{place_both && i % 2};

    for (auto xi = detail::begin_<d>(unplaced); xi != detail::end_<d>(unplaced);) {
      // attempt to place the dot, updating min_next_x[TOP|BTM] so we can skip dots that are
      // definitely not placeable (this is very important for performance, especially when binwidth
      // is large and many candidate dots are rejected)
      if (
        try_place_dot<d>(*xi, origin_rowi + row_offset[s], min_next_x[s]) ||
        (place_both && try_place_dot<d>(*xi, origin_rowi + row_offset[!s], min_next_x[!s]))
      ) {
        xi = erase_(unplaced, xi);
        if (place_both) s = !s;
      } else {
        ++xi;
      }

      // skip dots that are definitely not placeable in this row
      const auto min_next_x_anyd =
        place_both ? detail::min_<d>(min_next_x[TOP], min_next_x[BTM]) : min_next_x[TOP];
      xi = advance_to_at_least(unplaced, xi, min_next_x_anyd);
    }

    advance_row();
    return !unplaced.empty();
  }

  /// Place dots in `n_rows` rows, alternating directions.
  /// @tparam d placement direction of the first row
  /// @param n_rows Number of rows to place.
  /// @see `place_row()`
  template<Direction d>
  auto place_rows(std::ptrdiff_t n_rows) -> bool {
    while (
      n_rows-- > 0_z &&
      place_row<d>() &&
      n_rows-- > 0_z &&
      place_row<!d>()
    );
    return !unplaced.empty();
  }

  // PUBLIC METHODS ------------------------------------------------------------------------------
 public:
  /// Run the stratified swarm algorithm.
  auto place_dots() -> std::pair<Doubles, Doubles> {
    for (const auto& xs : xs_list) {
      row_num = 0_z;

      // we divide by xsize here so that all the distance calculations for checking
      // overlaps can be done in standardized units of 1 dot diameter, then we
      // multiply final positions by xsize and ysize before final output.
      for (const auto x : xs) unplaced.emplace_back(x / xsize);

      // place dots in rows, alternating direction (but also ensure every strata-th row alternates)
      while (
        place_rows<FWD>(strata) &&
        place_rows<REV>(strata)
      );
    }

    return {std::move(out_x_vec), std::move(out_y_vec)};
  }
};

}  // namespace ggdist::layout::swarm
