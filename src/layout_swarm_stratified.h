#pragma once

#include "util.h"

#include <algorithm>
#include <cmath>
#include <deque>
#include <functional>
#include <iterator>
#include <set>
#include <vector>

// stratified swarm layout --------------------------------------------------------------

/// Stratified variation of compact swarm layout
///
/// Alternative to compact swarm layout that places dots in alternating left/right sweeps along grid
/// lines, greedily placing the next-closest placeable dot (in x position) to the most
/// recently-placed dot in the same row.///
///
/// The distance between grid lines (`row_height`) is `ysize/strata`, where `strata` is a positive
/// integer. During placement, already-placed values in each row are stored in a set to allow
/// efficient searching for collisions within a row.
/// @tparam Doubles Input and output datatype for vectors of `double`s. Must be a contiguous
/// container (in the STL sense) of `double`s and must have a constructor that takes a single
/// integer and yields a container of that size. Examples include `std::vector<double>` and
/// `Rcpp::NumericVector`.
template<typename Doubles>
class StratifiedSwarm {
  // CONSTANTS -----------------------------------------------------------------------------------
  static constexpr double eps = relative_eps(1.0);

  // TYPES ---------------------------------------------------------------------------------------
  /// Direction of iteration when placing dots in a row.
  enum Direction : bool {
    FWD = false,
    REV = true
  };
  constexpr friend auto operator!(const Direction direction) -> Direction {
    return static_cast<Direction>(!static_cast<bool>(direction));
  };

  /// A single row of placed dots
  using Row = std::set<double>;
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
    const std::function<void()>& check_interrupt
  )
    : xs_list{xs_list},
      xsize{xsize},
      ysize{ysize},
      both{signed_side == 0},
      side{Side::from_signed(signed_side)},
      strata{strata},
      one_over_strata{1.0 / strata},
      check_interrupt{check_interrupt},
      n{sum_sizes(xs_list)},
      out_x_vec(n),
      out_y_vec(n),
      out_x_arr{out_x_vec.begin()},
      out_y_arr{out_y_vec.begin()},
      row_height{ysize * one_over_strata * side.direction()} {};

  // FIELDS --------------------------------------------------------------------------------------
 private:
  // inputs and derived values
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
  /// 1/strata
  const double one_over_strata;
  /// Callback used to check for interrupts during processing
  const std::function<void()>& check_interrupt;
  /// Total number of dots
  const std::ptrdiff_t n;

  // outputs
  /// Unnormalized x values.
  Doubles out_x_vec;
  /// Unnormalized y values.
  Doubles out_y_vec;
  /// C array backing `out_x_vec`
  double* const out_x_arr;
  /// C array backing `out_y_vec`
  double* const out_y_arr;

  /// Index of the next-to-be-placed value in out_x_vec / out_y_vec
  std::ptrdiff_t i = 0_z;

  /// Row height
  /// Height of a single fractional row (ysize / strata) times the direction of plotting.
  /// Positive if `side == TOP`, negative if `side == BTM`.
  const double row_height;

  /// Normalized x positions of unplaced dots in the group we are currently placing
  /// Input x values are divded by `xsize` prior to running the placement algorithm to simplify
  /// distance calculations.
  std::deque<double> unplaced;

  /// Rows of dots
  /// Contains the normalized x position of each placed dot in each row.
  Rows rows = {{}};

  /// Current row number.
  /// Distance from `origin_row_i` to the current row.
  /// - When `both == false`, this is also the index of the current row in `rows`.
  /// - When `both == true`, there are two current rows: `origin_row_i + current_row_num` and
  ///   `origin_row_i - current_row_num`.
  std::ptrdiff_t row_num = 0_z;

  /// Origin row.
  /// Iterator to the origin row in `rows` (i.e. the row at the axis).
  /// - When `both == false`, this is the base row of the plot (`rows.begin()`).
  /// - When `both == true`, the is the middle row (`rows.begin() + floor(rows.size() / 2)`).
  RowIt origin_row_i = rows.begin();

  // PRIVATE METHODS -----------------------------------------------------------------------------
 private:
  /// Attempt to place a dot in a target row
  /// @tparam reverse are we placing dots in reverse (from end to beginning)?
  /// @param x normalized x position of dot to attempt to place
  /// @param row_i iterator to row in `rows` to attempt to place `x` in
  /// @param min_next_x output parameter giving the next closest x position
  /// that a dot could be placed at in this row after `x` is placed
  /// @returns `true` if the dot was placed successfully
  template<Direction reverse>
  auto place_dot(const double x, const RowIt row_i, double& min_next_x) -> bool {
    auto x_insert_loc = row_i->end();

    // check +/- (strata - 1) rows from the target row to see if the dot overlaps an existing dot
    const auto first_row_i = row_i - std::min(strata - 1_z, row_i - rows.begin());
    const auto last_row_i = row_i + std::min(strata, rows.end() - row_i);
    for (auto test_row_i = first_row_i; test_row_i != last_row_i; ++test_row_i) {
      if (test_row_i->empty()) continue;

      const auto rows_from_target = std::abs(test_row_i - row_i);
      const auto y_offset = rows_from_target * one_over_strata;
      const auto x_distance = std::sqrt(1 - sq(y_offset)) - eps;

      auto x_loc_in_test_row = test_row_i->upper_bound(x);
      if (x_loc_in_test_row != test_row_i->end()) {
        const auto existing_dot_gt_x = *x_loc_in_test_row;
        if (x > existing_dot_gt_x - x_distance) {
          // overlap => can't place dot here
          min_next_x = existing_dot_gt_x + negate_if<reverse>(x_distance);
          return false;
        }
      }
      if (x_loc_in_test_row != test_row_i->begin()) {
        const auto existing_dot_lte_x = *std::prev(x_loc_in_test_row);
        if (x < existing_dot_lte_x + x_distance) {
          // overlap => can't place dot here
          min_next_x = existing_dot_lte_x + negate_if<reverse>(x_distance);
          return false;
        }
      }

      // if the test row is the target row we save x_insert_loc so we can give a hint to
      // speed up the call to row_i->insert() below
      if (rows_from_target == 0) x_insert_loc = x_loc_in_test_row;
    }

    // Place dot
    out_x_arr[i] = x * xsize;
    out_y_arr[i] = static_cast<double>(row_i - origin_row_i) * row_height;
    ++i;
    row_i->insert(x_insert_loc, x);
    min_next_x = x + negate_if<reverse>(1.0 - eps);

    if (i % 1024_z == 0_z) check_interrupt();
    return true;
  }

  /// Attempt to place dots in the current row
  /// @tparam reverse are we placing dots in reverse (from end to beginning)?
  /// @returns `true` if `unplaced` still has dots to place and `false` otherwise.
  template<Direction reverse>
  auto place_row() -> bool {
    if (unplaced.empty()) return false;

    constexpr auto min_x = reverse ? INF : -INF;
    double min_next_x_[2] = {min_x, min_x};
    std::ptrdiff_t row_offset[2] = {row_num, -row_num};

    const auto place_both = both && row_num > 0;  // center (origin) row only placed once
    // when place_both is true, we alternate trying the top or bottom first to balance placement
    // when place_both is false, the value of `s` is arbitrary, so `false` (=> TOP) is fine
    auto s = Side{place_both && i % 2};

    for (auto xi = begin_<reverse>(unplaced); xi != end_<reverse>(unplaced);) {
      const auto x = *xi;

      // attempt to place the dot, updating min_next_x_[TOP|BTM] so we can skip dots that are
      // definitely not placeable (this is very important for performance, especially when binwidth
      // is large and many candidate dots are rejected)
      if (
        place_dot<reverse>(x, origin_row_i + row_offset[s], min_next_x_[s]) ||
        (place_both && place_dot<reverse>(x, origin_row_i + row_offset[!s], min_next_x_[!s]))
      ) {
        xi = erase_(unplaced, xi);
        if (place_both) s = !s;
      } else {
        ++xi;
      }

      // skip dots that are definitely not placeable in this row
      const auto min_next_x =
        place_both ? min_<reverse>(min_next_x_[TOP], min_next_x_[BTM]) : min_next_x_[TOP];
      xi = advance_to_at_least(unplaced, xi, min_next_x);
    }

    // advance to next row (and ensure it exists)
    ++row_num;
    if (origin_row_i + row_num == rows.end()) {
      rows.emplace_back();
      origin_row_i = rows.begin();
      if (both) {
        rows.emplace_front();
        origin_row_i = rows.begin() + rows.size() / 2;
      }
    }

    return !unplaced.empty();
  }

  /// Place dots in `n_rows` rows, alternating directions.
  /// @param n_rows Number of rows to place.
  /// @see `place_row()`
  template<Direction reverse>
  auto place_rows(std::ptrdiff_t n_rows) -> bool {
    while (
      n_rows-- > 0_z &&
      place_row<reverse>() &&
      n_rows-- > 0_z &&
      place_row<!reverse>()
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
      unplaced.clear();
      for (const auto x : xs) unplaced.emplace_back(x / xsize);

      // place dots in rows, alternating direction (but also ensuring every strata-th row alternates)
      while (
        place_rows<FWD>(strata) &&
        place_rows<REV>(strata)
      );
    }

    return {std::move(out_x_vec), std::move(out_y_vec)};
  }
};
