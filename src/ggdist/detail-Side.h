#pragma once

#include "detail-math.h"

#include <compare>

namespace ggdist::detail {

/// One side of a dotplot.
/// Lightweight representation of a single side of a dotplot (does not represent "both", which
/// is converted to TOP) with conversion to other types:
/// | Side | bool  | int | .sign() |
/// |------|-------|-----|---------|
/// | TOP  | false | 0   |  1.0    |
/// | BTM  | true  | 1   | -1.0    |
struct Side {
  bool bottom;

  /// Convert signed side to a Side.
  /// signed_side | Side::from_sign(signed_side) |
  /// ------------| ---------------------------- |
  ///           1 | TOP                          |
  ///           0 | TOP                          |
  ///          -1 | BTM                          |
  /// sign() and from_signed() are purposely not inverses: from_signed() converts "both" to
  /// "top" because Side only ever represents a single side.
  template<Arithmetic T>
  static constexpr auto from_signed(const T sign) noexcept -> Side {
    return {sign <= T{-1}};
  }

  constexpr operator bool() const noexcept {
    return bottom;
  }

  /// Sign of this side.
  /// side | .sign() |
  ///  TOP |     1.0 |
  ///  BTM |    -1.0 |
  constexpr auto sign() const noexcept -> int {
    return 1 - bottom * 2;
  }

  /// The opposite side.
  friend constexpr auto operator!(const Side side) noexcept -> Side {
    return {!side.bottom};
  };

  /// Comparison of sides.
  /// Side is weakly ordered: both Sides are equivalent so that Sides do not affect comparisons
  /// (e.g. in tuples), which ensures that when placing dots on both sides, two dots with the same
  /// placement `y` height on opposite sides are considered to have equivalent height.
  friend constexpr auto operator<=>(const Side x, const Side y) noexcept -> std::weak_ordering {
    return std::weak_ordering::equivalent;
  };
};
constexpr inline auto TOP = Side{false};
constexpr inline auto BTM = Side{true};

}  // namespace ggdist::layout
