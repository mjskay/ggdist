#pragma once

#include <cmath>
#include <cstdlib>
#include <limits>
#include <type_traits>

namespace ggdist::detail {

template <typename T>
concept Arithmetic = std::is_arithmetic_v<T>;

/// Constant for positive infinity
constexpr inline auto INF = std::numeric_limits<double>::infinity();

/// Constant for golden ratio
constexpr inline auto PHI = 1.6180339887498949;

/// Square a value
template<typename T>
constexpr auto sq(const T x) noexcept(noexcept(x * x)) -> T {
  return x * x;
}

/// generic absolute value
template<Arithmetic T>
constexpr auto abs(T x) -> T {
  // std::abs() can compile down to a single branchless instruction, so we only want to use the
  // slower implementation when it is evaluated at compile time (since std::abs() isn't constexpr
  // until c++23). Can lead to a large speedup on big dotplots due to use of abs() in
  // EpsEquivalent<double>.
  if (std::is_constant_evaluated()) {
    if (x < T{0}) x *= T{-1};
    return x;
  } else {
    return std::abs(x);
  }
}

/// generic square root
template<Arithmetic T>
constexpr auto sqrt(const T x) -> T {
  return std::sqrt(x);
}

}  // namespace ggdist::detail
