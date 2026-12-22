#pragma once

#include "detail-math.h"

#include <cmath>
#include <compare>

namespace ggdist::detail {

/// Functor for `min()` with quasi-random tiebreaking.
/// To avoid the bias that would result by always returning the left or right argument in cases of a
/// tie, `TiebreakMin` (implicitly) tracks the number of calls that have resulted in a tie (n) and
/// uses the value of the golden ratio low-discrepency sequence tiebreak_n = (n * phi) mod 1 to pick
/// the value to return for the nth tie.
class TiebreakMin {
 private:
  /// Tiebreak state in [0, 1).
  /// We break toward `x` when `tiebreak < 0.5`.
  double tiebreak = 0.0;

 public:
  /// `min()` where the direction that ties are broken towards follows a golden ratio sequence.
  /// @tparam T Type of objects to compare.
  /// @param x,y objects to compare.
  /// @returns Equivalent of `std::min(x, y)` or `std::min(y, x)` depending on where we are in the
  /// sequence of tiebreak directions.
  template<typename T>
  auto operator()(const T& x, const T& y) -> const T& {
    const auto x_vs_y = x <=> y;
    if (x_vs_y == std::partial_ordering::less) return x;
    if (x_vs_y == std::partial_ordering::greater) return y;
    tiebreak = std::fmod(tiebreak + PHI, 1.0);
    return tiebreak < 0.5 ? x : y;
  }
};

}  // namespace ggdist::detail
