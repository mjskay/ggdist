#pragma once

#include <algorithm>
#include <cassert>
#include <cmath>
#include <iterator>
#include <limits>
#include <type_traits>
#include <utility>
#include <vector>

// constants --------------------------------------------------------------------------

constexpr inline auto INF = std::numeric_limits<double>::infinity();

constexpr inline auto PHI = 1.6180339887498949;

// literals ---------------------------------------------------------------------------

/// Size diff literal for C++ arrays / vectors
constexpr auto operator""_z(unsigned long long n) -> std::ptrdiff_t{
  return n;
}

/// Size literal for C++ arrays / vectors
constexpr auto operator""_uz(unsigned long long n) -> std::size_t{
  return n;
}

// meta-programming -------------------------------------------------------------------

/// std::is_constant_evaluated() from c++20
constexpr auto is_constant_evaluated() noexcept -> bool {
#if defined(__cpp_lib_is_constant_evaluated) && __cpp_lib_is_constant_evaluated >= 201811L
  return std::is_constant_evaluated();
#elif defined(__has_builtin)
 #if __has_builtin(__builtin_is_constant_evaluated)
  return __builtin_is_constant_evaluated();
 #else
  return false;
 #endif
#else
  return false;
#endif
}

// math ---------------------------------------------------------------------------

/// square a value
template<typename V>
constexpr auto sq(const V x) noexcept(noexcept(x * x)) -> V {
  return x * x;
}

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
    if (x < y) {
      return x;
    } else if (y < x) {
      return y;
    } else {
      tiebreak = std::fmod(tiebreak + PHI, 1.0);
      return tiebreak < 0.5 ? x : y;
    }
  }
};

/// generic absolute value
template<typename T, std::enable_if_t<std::is_arithmetic_v<T>, bool> = true>
constexpr auto abs_(T x) -> T {
  // std::abs() can compile down to a single branchless instruction, so it's worth the backport
  // of is_constant_evaluated() to get it working in C++17. Can lead to a large speedup on big
  // dotplots due to use of abs_() in EpsEquivalent<double>.
  if (is_constant_evaluated()) {
    if (x < T{0}) x *= T{-1};
    return x;
  } else {
    return std::abs(x);
  }
}

/// generic square root
template<typename T, std::enable_if_t<std::is_arithmetic_v<T>, bool> = true>
constexpr auto sqrt_(const T x) -> T {
  return std::sqrt(x);
}

/// Relative epsilon for a single value
template<typename Numeric>
constexpr auto relative_eps(const Numeric x) -> Numeric {
  return  x * (0x1p8 * std::numeric_limits<Numeric>::epsilon());
}

/// Comparative epsilon for two values
/// Uses the max of their relative epsilons and an absolute epsilon
template<typename Numeric>
constexpr auto comparative_eps(const Numeric x, const Numeric y) -> Numeric {
  return relative_eps(std::max({abs_(x), abs_(y), static_cast<Numeric>(1)}));
}
static_assert(comparative_eps(0.5, -0.75) == relative_eps(1.0));

// comparison ---------------------------------------------------------------------

/// Numeric type that compares equivalent to other values within relative epsilon
/// @tparam T A numeric type (e.g. `double`)
template<typename T, std::enable_if_t<std::is_arithmetic_v<T>, bool> = true>
struct EpsEquivalent {
  T value;

  template<typename Numeric, std::enable_if_t<std::is_arithmetic_v<Numeric>, bool> = true>
  constexpr explicit operator Numeric() const {
    return static_cast<T>(value);
  }

  constexpr friend auto operator==(EpsEquivalent x, EpsEquivalent y) -> bool {
    return abs_(x.value - y.value) < comparative_eps(x.value, y.value);
  }

  constexpr friend auto operator!=(const EpsEquivalent x, const EpsEquivalent y) -> bool {
    return !(x == y);
  }

  constexpr friend auto operator<(const EpsEquivalent x, const EpsEquivalent y) -> bool {
    return x.value < y.value && x != y;
  }

  constexpr friend auto operator>(const EpsEquivalent x, const EpsEquivalent y) -> bool {
    return x.value > y.value && x != y;
  }

  constexpr friend auto operator<=(const EpsEquivalent x, const EpsEquivalent y) -> bool {
    return x.value < y.value || x == y;
  }

  constexpr friend auto operator>=(const EpsEquivalent x, const EpsEquivalent y) -> bool {
    return x.value > y.value || x == y;
  }

  constexpr friend auto operator+(const EpsEquivalent x) -> EpsEquivalent {
    return x;
  }
  constexpr friend auto operator+(const EpsEquivalent x, const EpsEquivalent y) -> EpsEquivalent {
    return {x.value + y.value};
  }
  constexpr friend auto operator+(const EpsEquivalent x, const T y) -> EpsEquivalent {
    return {x.value + y};
  }
  constexpr friend auto operator+(const T x, const EpsEquivalent y) -> EpsEquivalent {
    return {x + y.value};
  }
  constexpr auto operator+=(const EpsEquivalent y) -> EpsEquivalent& {
    this->value += y.value;
    return *this;
  }

  constexpr friend auto operator-(const EpsEquivalent x) -> EpsEquivalent {
    return {-x.value};
  }
  constexpr friend auto operator-(const EpsEquivalent x, const EpsEquivalent y) -> EpsEquivalent {
    return {x.value - y.value};
  }
  constexpr friend auto operator-(const EpsEquivalent x, const T y) -> EpsEquivalent {
    return {x.value - y};
  }
  constexpr friend auto operator-(const T x, const EpsEquivalent y) -> EpsEquivalent {
    return {x - y.value};
  }
  constexpr auto operator-=(const EpsEquivalent y) -> EpsEquivalent& {
    this->value -= y.value;
    return *this;
  }

  constexpr friend auto operator*(const EpsEquivalent x, const EpsEquivalent y) -> EpsEquivalent {
    return {x.value * y.value};
  }
  constexpr friend auto operator*(const EpsEquivalent x, const T y) -> EpsEquivalent {
    return {x.value * y};
  }
  constexpr friend auto operator*(const T x, const EpsEquivalent y) -> EpsEquivalent {
    return {x * y.value};
  }
  constexpr auto operator*=(const EpsEquivalent y) -> EpsEquivalent& {
    this->value *= y.value;
    return *this;
  }

  constexpr friend auto operator/(const EpsEquivalent x, const EpsEquivalent y) -> EpsEquivalent {
    return {x.value / y.value};
  }
  constexpr friend auto operator/(const EpsEquivalent x, const T y) -> EpsEquivalent {
    return {x.value / y};
  }
  constexpr friend auto operator/(const T x, const EpsEquivalent y) -> EpsEquivalent {
    return {x / y.value};
  }
  constexpr auto operator/=(const EpsEquivalent y) -> EpsEquivalent& {
    this->value /= y.value;
    return *this;
  }

  constexpr friend auto abs_(const EpsEquivalent x) -> EpsEquivalent {
    return {abs_(x.value)};
  }
  constexpr friend auto sqrt_(const EpsEquivalent x) -> EpsEquivalent {
    return {sqrt_(x.value)};
  }
};

/// Literal for epsilon-equivalent doubles
constexpr auto operator""_ed(long double x) -> EpsEquivalent<double> {
  return {static_cast<double>(x)};
}
constexpr auto operator""_ed(unsigned long long x) -> EpsEquivalent<double> {
  return {static_cast<double>(x)};
}

using EpsDouble = EpsEquivalent<double>;

static_assert(std::is_aggregate_v<EpsEquivalent<double>>);
static_assert(EpsEquivalent<double>{1.0} == EpsEquivalent<double>{1.0});
static_assert(EpsEquivalent<double>{1.0} == EpsEquivalent<double>{1.0 - relative_eps(1.0) / 2.0});
static_assert(EpsEquivalent<double>{1.0} == EpsEquivalent<double>{1.0 + relative_eps(1.0) / 2.0});
static_assert(EpsEquivalent<double>{1.0} != EpsEquivalent<double>{1.0 - relative_eps(1.0)});
static_assert(EpsEquivalent<double>{1.0 - relative_eps(1.0)} != EpsEquivalent<double>{1.0});
static_assert(EpsEquivalent<double>{1.0 - relative_eps(1.0)} < EpsEquivalent<double>{1.0});
static_assert(EpsEquivalent<double>{1.0 - relative_eps(1.0) / 2.0} <= EpsEquivalent<double>{1.0});
static_assert(EpsEquivalent<double>{1.0} > EpsEquivalent<double>{1.0 - relative_eps(1.0)});
static_assert(EpsEquivalent<double>{1.0} >= EpsEquivalent<double>{1.0 - relative_eps(1.0)});

// container helpers ---------------------------------------------------------------------------

/// Type for signed size of a container
template<typename C>
using container_ssize_t =
  std::common_type_t<std::ptrdiff_t, std::make_signed_t<decltype(std::declval<C>().size())>>;

/// Signed size of a container (from C++20)
template<typename C>
constexpr auto ssize_(const C& container) -> container_ssize_t<C> {
  return static_cast<container_ssize_t<C>>(container.size());
}

/// Signed sum of sizes of a container of containers
template<typename Cs>
constexpr auto sum_sizes(const Cs& containers) -> container_ssize_t<typename Cs::value_type> {
  auto n = container_ssize_t<typename Cs::value_type>{0};
  for (const auto& c : containers) n += c.size();
  return n;
}

/// Remove gap between two intervals
/// Given iterators `x_0 <= x_n <= y_0 <= y_n` representing intervals `[x_0, x_n)` and `[y_0, y_n)`
/// with a (possible) gap between them, remove the gap `[x_n, y_0)` and return lower and upper
/// bounds of the combined interval. Removal is done by moving the smaller interval to be adjacent
/// to the larger. The length of the underlying sequence is not changed.
/// @param x_0,x_n Bounds of the right-open interval `[x_0, x_n)`
/// @param y_0,y_n Bounds of the right-open interval `[y_0, y_n)`
/// @returns `{lo, hi}` Bounds of the right-open interval `[lo, hi)` containing the concatenation of
/// `[x_0, x_n)` and `[y_0, y_n)`.
/// @complexity `O(min(x_n - x_0, y_n - y_0))`
template<typename It>
constexpr auto remove_gap(const It x_0, const It x_n, const It y_0, const It y_n) -> std::pair<It, It> {
  if (x_n == y_0) return {x_0, y_n};
  const auto n_x = x_n - x_0;
  if (n_x == 0) return {y_0, y_n};
  const auto n_y = y_n - y_0;
  if (n_y == 0) return {x_0, x_n};

  if (n_x < n_y) {
    return {std::move_backward(x_0, x_n, y_0), y_n};
  } else {
    return {x_0, std::move(y_0, y_n, x_n)};
  }
}

template<typename It>
struct Slice {
  It lo;
  It hi;

  constexpr auto begin() const -> It {
    return lo;
  }
  constexpr auto end() const -> It {
    return hi;
  }
  constexpr auto empty() const -> bool {
    return lo == hi;
  }
};

// reversible sequence helpers ------------------------------------------------------

// These helpers allow us to write the core stratified swarm placement methods in a way that
// is agnostic to whether we are iterating forward or backward through the candidate dots.

/// begin iterator for forward or reverse iteration
/// @tparam reverse iterate in reverse?
/// @tparam C container type
/// @param container object to iterate over
template<bool reverse, typename C>
constexpr auto begin_(C& container) {
  if constexpr (reverse) {
    return container.rbegin();
  } else {
    return container.begin();
  }
}

/// end iterator for forward or reverse iteration
/// @tparam reverse iterate in reverse?
/// @tparam C container type
/// @param container object to iterate over
template<bool reverse, typename C>
constexpr auto end_(C& container) {
  if constexpr (reverse) {
    return container.rend();
  } else {
    return container.end();
  }
}

/// Is `It` a reverse iterator?
template<typename It, typename = std::void_t<>>
struct is_reverse_iterator : std::false_type {};
template<typename It>
struct is_reverse_iterator<It, std::void_t<decltype(std::declval<It>().base())>>
  : std::is_base_of<decltype(std::reverse_iterator(std::declval<It>().base())), It> {};
template<typename It>
constexpr inline auto is_reverse_iterator_v = is_reverse_iterator<It>::value;

static_assert(!is_reverse_iterator_v<std::vector<double>::iterator>);
static_assert(!is_reverse_iterator_v<std::vector<double>::const_iterator>);
static_assert(is_reverse_iterator_v<std::vector<double>::reverse_iterator>);
static_assert(is_reverse_iterator_v<std::vector<double>::const_reverse_iterator>);

/// Is `It` a const iterator?
template<typename It, typename = std::void_t<>>
struct is_const_iterator : std::false_type {};
template<typename It>
struct is_const_iterator<It, std::void_t<typename std::iterator_traits<It>::reference>>
  : std::is_const<std::remove_reference_t<typename std::iterator_traits<It>::reference>> {};
template<typename It>
constexpr inline auto is_const_iterator_v = is_const_iterator<It>::value;

static_assert(!is_const_iterator_v<std::vector<double>::iterator>);
static_assert(!is_const_iterator_v<std::vector<double>::reverse_iterator>);
static_assert(is_const_iterator_v<std::vector<double>::const_iterator>);
static_assert(is_const_iterator_v<std::vector<double>::const_reverse_iterator>);

/// Erase an element from a container via a (possibly reversed) iterator
/// @tparam C container type
/// @tparam It iterator type
/// @param container object to erase from
/// @param it iterator pointing at element to erase
template<typename C, typename It>
constexpr auto erase_(C& container, const It it) -> It {
  if constexpr (is_reverse_iterator_v<It>) {
    return std::reverse_iterator(container.erase(std::next(it).base()));
  } else {
    return container.erase(it);
  }
}

/// Optionally negate a value
/// @tparam negate negate the value?
/// @param value value to negate (if `negate` is `true`)
/// @returns `value` or `-value`
template<bool negate, typename V>
constexpr auto negate_if(const V value) -> V {
  if constexpr (negate) {
    return -value;
  } else {
    return value;
  }
}

/// Reversible minimum
/// @tparam reverse take maximum instead of minimum?
/// @param a first value
/// @param b second value
/// @returns minimum (or maximum) of `a` and `b`
template<bool reverse, typename V>
constexpr auto min_(const V& a, const V& b) -> const V& {
  if constexpr (reverse) {
    return std::max<V>(a, b);
  } else {
    return std::min<V>(a, b);
  }
}

/// Advance an iterator on a container to at least `min_value`
/// @tparam C container type
/// @tparam It iterator type (may be const and/or reverse)
/// @param container sorted container
/// @param it current iterator position
/// @param min_value minimum value to advance to
/// @returns An iterator `>= it` to the first position at `min_value` (if `min_value` is in
/// `container`) or the first position after `min_value` in the direction that `it` advances (if
/// `min_value` is not in `container`).
template<
  typename C,
  typename It,
  typename V = typename C::value_type,
  typename Comp = std::less<std::remove_reference_t<std::remove_cv_t<V>>>
>
inline auto advance_to_at_least(C& container, It it, V&& min_value, Comp&& comp = {}) -> It {
  if constexpr (is_reverse_iterator_v<It> && is_const_iterator_v<It>) {
    return std::reverse_iterator(
      std::upper_bound(
        container.cbegin(), it.base(), std::forward<V>(min_value), std::forward<Comp>(comp)
      )
    );
  } else if constexpr (is_reverse_iterator_v<It>) {
    return std::reverse_iterator(
      std::upper_bound(
        container.begin(), it.base(), std::forward<V>(min_value), std::forward<Comp>(comp)
      )
    );
  } else if constexpr (is_const_iterator_v<It>) {
    return std::lower_bound(
      it, container.cend(), std::forward<V>(min_value), std::forward<Comp>(comp)
    );
  } else {
    return std::lower_bound(
      it, container.end(), std::forward<V>(min_value), std::forward<Comp>(comp)
    );
  }
}

/// Split a container before a location, returning the first half and leaving the second half.
/// Splits `source`, returning the lower half, `[source.begin(), loc)`, by RVO and leaving
/// `[loc, source.end())` in `source`. The newly returned container is actually the old container
/// with `[hi, source.end())` removed (since this is efficient on vectors of trivially destructable
/// objects) and the source container is swapped with a new container that has `[hi, source.end())`
/// copied into it.
template<typename C, typename It>
auto split_before(C& source, const It hi) -> C {
  if (hi == source.begin()) return {};
  const It end = source.end();
  auto dest = std::exchange(source, C(std::make_move_iterator(hi), std::make_move_iterator(end)));
  dest.erase(hi, end);
  return dest;
}

// iteration direction -----------------------------------------

/// Direction of iteration.
enum Direction : bool {
  FWD = false,
  REV = true
};
constexpr auto operator!(const Direction direction) -> Direction {
  return static_cast<Direction>(!static_cast<bool>(direction));
};

// dotplot side ------------------------------------------------

/// One side of a dotplot.
/// Lightweight representation of a single side of a dotplot (does not represent "both", which
/// is converted to TOP) with conversion to other types:
/// | Side | bool  | int | .direction() |
/// |------|-------|-----|--------------|
/// | TOP  | false | 0   |  1.0         |
/// | BTM  | true  | 1   | -1.0         |
struct Side {
  bool bottom;

  /// Convert signed side to a Side.
  /// signed_side | Side::from_sign(signed_side) |
  /// ------------| ---------------------------- |
  ///           1 | TOP                          |
  ///           0 | TOP                          |
  ///          -1 | BTM                          |
  /// direction() and from_signed() are purposely not inverses: from_signed() converts "both" to
  /// "top" because Side only ever represents a single side.
  template<typename Numeric>
  static constexpr auto from_signed(const Numeric sign) noexcept(noexcept(sign <= -1)) -> Side {
    return {sign <= -1};
  }

  constexpr operator bool() const noexcept {
    return bottom;
  }

  /// Direction.
  /// side | .direction() |
  ///  TOP |          1.0 |
  ///  BTM |         -1.0 |
  constexpr auto direction() const noexcept -> int {
    return 1 - bottom * 2;
  }

  /// The opposite side.
  friend constexpr auto operator!(const Side side) noexcept -> Side {
    return {!side.bottom};
  };

  /// Comparison of sides.
  /// Side is weakly ordered (`x < y` is always `false`) so that Sides do not affect comparisons
  /// (e.g. in tuples), which ensures that when placing dots on both sides, two dots with the same
  /// placement `y` height on opposite sides are considered to have equivalent height.
  friend constexpr auto operator<(const Side x, const Side y) noexcept -> bool {
    return false;
  };
};
constexpr inline auto TOP = Side{false};
constexpr inline auto BTM = Side{true};

// search ------------------------------------------------------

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
template<typename It, typename F>
inline auto unimodal_min(It lo, It hi, const F f) -> std::pair<decltype(f(*lo)), It> {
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
