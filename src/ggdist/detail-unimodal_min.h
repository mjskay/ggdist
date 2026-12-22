#pragma once

#include "detail-literals.h"
#include "detail-math.h"

#include <cassert>
#include <cmath>
#include <iterator>
#include <utility>

namespace ggdist::detail {

/// Find minimum of unimodal f(*x) for x in the sequence [lo, hi).
/// Uses a golden section search designed for expensive functions: it avoids re-evaluating f() on
/// already-checked values.
/// Uses the less than operator to compare values: The type returned by `f(*x)` must have an
/// implementation of `<` that is weakly ordered. Ties are broken in favor of later values in the
/// sequence.
/// @param lo iterator to lower limit of interval on a container of sorted values.
/// @param hi iterator to upper limit of interval on a container of sorted values.
/// Must have `hi > lo` (i.e. the sequence must have length >= 1).
/// @param f function to be minimized, taking values of the type pointed to by `lo` and `hi`
/// @returns `{m, it}` a pair containing:
///  - `m = f(*it)`: The minimum value of `f`
///  - `it`: An iterator pointing to the location of the minimum value of `f` in the interval
template<std::random_access_iterator It>
inline auto unimodal_min(It lo, It hi, std::invocable<decltype(*lo)> auto&& f)
  -> std::pair<decltype(f(*lo)), It> {
  assert(hi > lo);
  if (*lo == *(hi - 1_z)) return {f(*(hi - 1_z)), hi - 1_z};  // f is constant or n = 1

  auto f_lo = f(*lo);
  auto best = lo;
  auto f_best = f_lo;

  // to behave better in cases of functions that are not actually unimodal, we keep track of the
  // lowest value as we go rather than just determining it from the final three points.
  const auto add_guess = [&best, &f_best](const auto guess, const auto f_guess) {
    if (f_guess < f_best || (!(f_best < f_guess) && best < guess)) {
      best = guess;
      f_best = f_guess;
    }
  };

  if (hi - lo > 3_z) {
    // we want to make sure we always check both endpoints, but the upper endpoint is only
    // guaranteed to be evaluated by the algorithm if the function is actually unimodal, so if we
    // have 4 values we check the last value then reduce the search space by 1.
    --hi;
    add_guess(hi, f(*hi));
  }

  // Initialize probe points
  // At this point we know that n is >= 2. We initialize as follows:
  //         lo, m1, m2, hi
  // n = 2: [ 0,  1,  1,  2)
  // n = 3: [ 0,  1,  2,  3)
  // n = 4: [ 0,  2,  3,  4)
  // n = 5: [ 0,  2,  3,  5)
  //   ...
  // This initialization ensures:
  //   lo  <  m1  <= m2  <  hi   (for n = 2)
  //   lo  <  m1  <  m2  <  hi   (for n > 2)

  auto m1 = lo + std::round((hi - lo) * (2.0 - PHI));
  auto f_m1 = f(*m1);
  add_guess(m1, f_m1);

  auto m2 = m1 + std::round((hi - m1) * (2.0 - PHI));
  auto f_m2 = m1 == m2 ? f_m1 : f(*m2);
  add_guess(m2, f_m2);

  while (hi - lo > 3_z) {
    if (f_m1 < f_m2) {
      // minimum is in [lo, m2):
      //    [lo,     m1, m2, hi)
      //     vv      vv  vv
      // -> [lo, m1, m2, hi)
      //         ^^
      //         new
      hi = m2;

      // use old m1 as new m2
      m2 = m1;
      f_m2 = f_m1;

      // compute new m1
      if (m2 - lo > 1_z) {
        // m2 - lo > 1 implies 1 <= round((m2 - lo) * (2.0 - PHI)) < (m2 - lo),
        // so the new m1 (below) will satisfy lo < m1 < m2
        m1 -= std::round((m2 - lo) * (2.0 - PHI));
        f_m1 = f(*m1);
        add_guess(m1, f_m1);
      }
    } else {
      // minimum is in [m1, hi):
      //    [lo, m1, m2,     hi)
      //         vv  vv      vv
      // ->     [lo, m1, m2, hi)
      //                 ^^
      //                 new
      lo = m1;
      f_lo = f_m1;

      // use old m2 as new m1
      m1 = m2;
      f_m1 = f_m2;

      // compute new m2
      if (hi - m1 > 1_z) {
        // hi - m1 > 1 implies 1 <= round((hi - m1) * (2.0 - PHI)) < (hi - m1),
        // so the new m2 (below) will satisfy m1 < m2 < hi
        m2 += std::round((hi - m2) * (2.0 - PHI));
        f_m2 = f(*m2);
        add_guess(m2, f_m2);
      }
    }
  }

  // We should always converge to something like:
  //             [lo, m1, m2, hi)
  //     == lo + [ 0,  1,  1,  2)
  // or:
  //             [lo, m1, m2, hi)
  //     == lo + [ 0,  1,  2,  3)
  // This way we know that the minimum is in either lo, m1, or m2, and
  // that f(*lo), f(*m1), and f(*m2) have already been evaluated.
  assert(m1 - lo <= 1_z && m2 - m1 <= 1_z && hi - m2 <= 1_z);

  return {f_best, best};
}

}  // namespace ggdist::detail
