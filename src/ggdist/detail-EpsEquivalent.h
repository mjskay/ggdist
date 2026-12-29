#pragma once

#include "detail-math.h"

#include <algorithm>
#include <compare>
#include <limits>
#include <type_traits>

namespace ggdist::detail {

/// Relative epsilon for a single value
template<Arithmetic T>
constexpr auto relative_eps(const T x) -> T {
  return  x * (0x1p8 * std::numeric_limits<T>::epsilon());
}

/// Comparative epsilon for two values
/// Uses the max of their relative epsilons and an absolute epsilon
template<Arithmetic T>
constexpr auto comparative_eps(const T x, const T y) -> T {
  return relative_eps(std::max({abs(x), abs(y), static_cast<T>(1)}));
}
static_assert(comparative_eps(0.5, -0.75) == relative_eps(1.0));
static_assert(comparative_eps(0.0, 0.0) == relative_eps(1.0));
static_assert(comparative_eps(INF, 0.0) == INF);

/// Numeric type that compares equivalent to other values within relative epsilon
/// @tparam T A numeric type (e.g. `double`)
template<Arithmetic T>
struct EpsEquivalent {
  T value;

  template<Arithmetic U>
  constexpr explicit operator U() const {
    return static_cast<U>(value);
  }

  constexpr auto eps() const -> EpsEquivalent {
    return {relative_eps(std::max(abs(value), static_cast<T>(1)))};
  }

  constexpr friend auto operator==(const EpsEquivalent x, const EpsEquivalent y) -> bool {
    return abs(x.value - y.value) < comparative_eps(x.value, y.value);
  }

  constexpr friend auto operator<=>(const EpsEquivalent x, const EpsEquivalent y)
    -> std::common_type_t<std::weak_ordering, std::compare_three_way_result_t<T>> {
    if (x == y) return std::weak_ordering::equivalent;
    return x.value <=> y.value;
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
};

template<Arithmetic T>
constexpr auto abs(const EpsEquivalent<T> x) -> EpsEquivalent<T> {
  return {abs(x.value)};
}

template<Arithmetic T>
constexpr auto sqrt(const EpsEquivalent<T> x) -> EpsEquivalent<T> {
  return {sqrt(x.value)};
}

/// Literal for epsilon-equivalent doubles
inline namespace literals {

  constexpr auto operator""_ed(long double x) -> EpsEquivalent<double> {
    return {static_cast<double>(x)};
  }
  constexpr auto operator""_ed(unsigned long long x) -> EpsEquivalent<double> {
    return {static_cast<double>(x)};
  }

}  // namespace literals

using EpsDouble = EpsEquivalent<double>;

static_assert(std::is_aggregate_v<EpsEquivalent<double>>);
static_assert(EpsEquivalent<double>{1.0} == EpsEquivalent<double>{1.0});
static_assert(EpsEquivalent<double>{1.0} == EpsEquivalent<double>{1.0 - relative_eps(1.0) / 2.0});
static_assert(EpsEquivalent<double>{1.0} == EpsEquivalent<double>{1.0 + relative_eps(1.0) / 2.0});
static_assert(EpsEquivalent<double>{1.0} != EpsEquivalent<double>{1.0 - relative_eps(1.0)});
static_assert(EpsEquivalent<double>{1.0 - relative_eps(1.0) / 2.0} <=> EpsEquivalent<double>{1.0} == std::weak_ordering::equivalent);
static_assert(EpsEquivalent<double>{1.0} <= EpsEquivalent<double>{1.0 - relative_eps(1.0)/2.0});
static_assert(EpsEquivalent<double>{1.0 - relative_eps(1.0)} != EpsEquivalent<double>{1.0});
static_assert(!(EpsEquivalent<double>{1.0 - relative_eps(1.0 / 2.0)} != EpsEquivalent<double>{1.0}));
static_assert(EpsEquivalent<double>{1.0 - relative_eps(1.0)} < EpsEquivalent<double>{1.0});
static_assert(!(EpsEquivalent<double>{1.0 - relative_eps(1.0) / 2.0} < EpsEquivalent<double>{1.0}));
static_assert(EpsEquivalent<double>{1.0 - relative_eps(1.0) / 2.0} <= EpsEquivalent<double>{1.0});
static_assert(EpsEquivalent<double>{1.0} > EpsEquivalent<double>{1.0 - relative_eps(1.0)});
static_assert(EpsEquivalent<double>{1.0} >= EpsEquivalent<double>{1.0 - relative_eps(1.0)});

}  // namespace ggdist::detail
