#pragma once

#include <cassert>

namespace ctr {

[[nodiscard]] consteval auto is_debug_context() -> bool {
#ifdef NDEBUG
  return false;
#else
  return true;
#endif
}

#define DEBUG_ASSERT(expr)                   \
  do {                                       \
    if constexpr (ctr::is_debug_context()) { \
      assert(expr);                          \
    }                                        \
  } while (0)

}  // namespace ctr
