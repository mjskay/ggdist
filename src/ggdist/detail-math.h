#pragma once

#include <cmath>
#include <cstdlib>
#include <limits>

namespace ggdist::detail {

/// Constant for positive infinity
constexpr inline auto INF = std::numeric_limits<double>::infinity();

/// Constant for golden ratio
constexpr inline auto PHI = 1.6180339887498949;

/// Square a value
template<typename T>
constexpr auto sq(const T x) noexcept(noexcept(x * x)) -> T {
  return x * x;
}

/// `std::is_constant_evaluated()` from C++20 for C++17
/// Needed to implement constexpr `abs_()` prior to C++20 without making runtime `abs_()` slow.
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

/// generic absolute value
template<typename T, std::enable_if_t<std::is_arithmetic_v<T>, bool> = true>
constexpr auto abs(T x) -> T {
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
constexpr auto sqrt(const T x) -> T {
  return std::sqrt(x);
}

}  // namespace ggdist::detail
