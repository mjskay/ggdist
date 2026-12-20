#pragma once

#include <cstddef>

namespace ggdist::detail {

inline namespace literals {

  /// Size diff literal for C++ arrays / vectors
  constexpr auto operator""_z(unsigned long long n) -> std::ptrdiff_t {
    return n;
  }

  /// Size literal for C++ arrays / vectors
  constexpr auto operator""_uz(unsigned long long n) -> std::size_t {
    return n;
  }

}  // namespace literals
}  // namespace ggdist::detail
