#pragma once

#include "detail-math.h"

#include <algorithm>
#include <limits>
#include <type_traits>

namespace ggdist::detail {

/// Relative epsilon for a single value
template<typename Numeric>
constexpr auto relative_eps(const Numeric x) -> Numeric {
  return  x * (0x1p8 * std::numeric_limits<Numeric>::epsilon());
}

/// Comparative epsilon for two values
/// Uses the max of their relative epsilons and an absolute epsilon
template<typename Numeric>
constexpr auto comparative_eps(const Numeric x, const Numeric y) -> Numeric {
  return relative_eps(std::max({abs(x), abs(y), static_cast<Numeric>(1)}));
}
static_assert(comparative_eps(0.5, -0.75) == relative_eps(1.0));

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
    return abs(x.value - y.value) < comparative_eps(x.value, y.value);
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
};

template<typename T>
constexpr auto abs(const EpsEquivalent<T> x) -> EpsEquivalent<T> {
  return {abs(x.value)};
}

template<typename T>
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
static_assert(EpsEquivalent<double>{1.0 - relative_eps(1.0)} != EpsEquivalent<double>{1.0});
static_assert(EpsEquivalent<double>{1.0 - relative_eps(1.0)} < EpsEquivalent<double>{1.0});
static_assert(EpsEquivalent<double>{1.0 - relative_eps(1.0) / 2.0} <= EpsEquivalent<double>{1.0});
static_assert(EpsEquivalent<double>{1.0} > EpsEquivalent<double>{1.0 - relative_eps(1.0)});
static_assert(EpsEquivalent<double>{1.0} >= EpsEquivalent<double>{1.0 - relative_eps(1.0)});

}  // namespace ggdist::detail
