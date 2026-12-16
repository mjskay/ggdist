#pragma once

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <limits>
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

/// std::is_constant_evaluated() from C++20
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
template<typename T>
constexpr auto sq(const T x) noexcept(noexcept(x * x)) -> T {
  return x * x;
}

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

// container helpers ---------------------------------------------------------------------------

/// Type for signed size of a container
template<typename C>
using container_ssize_t =
  std::common_type_t<std::ptrdiff_t, std::make_signed_t<decltype(std::declval<C>().size())>>;

/// Signed sum of sizes of a container of containers
template<typename Cs>
constexpr auto sum_sizes(const Cs& containers) -> container_ssize_t<typename Cs::value_type> {
  auto n = container_ssize_t<typename Cs::value_type>{0};
  for (const auto& c : containers) n += c.size();
  return n;
}

/// Remove gap between two intervals in a container.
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

/// Split a container before a location, returning the first half and leaving the second half.
/// Splits `source`, returning the lower half, `[source.begin(), loc)`, by RVO and leaving
/// `[loc, source.end())` in `source`. The newly returned container is actually the old container
/// with `[hi, source.end())` removed (since this is efficient on vectors of trivially destructable
/// objects) and the source container is swapped with a new container that has `[hi, source.end())`
/// copied into it.
template<typename C, typename It>
auto split_before(C& source, const It hi) -> C {
  if (hi == source.begin()) return {};
  auto dest = C{std::make_move_iterator(hi), std::make_move_iterator(source.end())};
  source.erase(hi, source.end());
  std::swap(source, dest);
  return dest;
}

/// Lightweight representation of a slice `[lo, hi)` on a container.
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

/// Direction of iteration.
enum Direction : bool {
  FWD = false,
  REV = true
};
constexpr auto operator!(const Direction direction) -> Direction {
  return static_cast<Direction>(!static_cast<bool>(direction));
};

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

/// begin iterator for forward or reverse iteration
/// @tparam reverse iterate in reverse?
/// @tparam C container type
/// @param container object to iterate over
template<Direction reverse, typename C>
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
template<Direction reverse, typename C>
constexpr auto end_(C& container) {
  if constexpr (reverse) {
    return container.rend();
  } else {
    return container.end();
  }
}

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
template<Direction reverse, typename V>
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
