#pragma once

#include <algorithm>
#include <array>
#include <bit>
#include <climits>
#include <concepts>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <ranges>
#include <type_traits>

#include "ctr/debug.hpp"
#include "ctr/type_traits.hpp"

namespace ctr {

namespace detail {

template <typename T>
[[nodiscard]] constexpr auto bit_size_of() -> std::size_t {
  return CHAR_BIT * sizeof(T);
}

template <std::size_t N>
[[nodiscard]] consteval auto smalles_n_bit_type() {
  if constexpr (N <= bit_size_of<std::uint8_t>()) {
    return std::type_identity<std::uint8_t>{};
  } else if constexpr (N <= bit_size_of<std::uint16_t>()) {
    return std::type_identity<std::uint16_t>{};
  } else if constexpr (N <= bit_size_of<std::uint32_t>()) {
    return std::type_identity<std::uint32_t>{};
  } else if constexpr (N <= bit_size_of<std::uint64_t>()) {
    return std::type_identity<std::uint64_t>{};
  } else if constexpr (bit_size_of<std::uintmax_t>() >= bit_size_of<std::uint64_t>() &&
                       N <= bit_size_of<std::uintmax_t>()) {
    return std::type_identity<std::uintmax_t>{};
  } else {
    return std::type_identity<void>{};
    static_assert(N <= bit_size_of<std::uintmax_t>(),
                  "N is too large to be represented by any standard unsigned integer type");
  }
}

template <std::size_t N>
struct BitSetImpl;

template <>
struct BitSetImpl<0> {
  using Self = BitSetImpl<0>;

  constexpr BitSetImpl() = default;
  constexpr BitSetImpl(const Self&) = default;
  constexpr auto operator=(const Self&) -> Self& = default;
  constexpr BitSetImpl(Self&&) = default;
  constexpr auto operator=(Self&&) -> Self& = default;
  constexpr ~BitSetImpl() = default;

  template <std::unsigned_integral T>
  constexpr explicit BitSetImpl(T /*unused*/) {}

  constexpr void bit_and_assign(const Self& /*rhs*/) {}
  constexpr void bit_or_assign(const Self& /*rhs*/) {}
  constexpr void bit_xor_assign(const Self& /*rhs*/) {}
  constexpr void shl_assign(std::size_t /*shift*/) {}
  constexpr void shr_assign(std::size_t /*shift*/) {}

  constexpr void set() {}
  constexpr void set(std::size_t pos) { DEBUG_ASSERT(pos == 0); }

  constexpr void reset() {}
  constexpr void reset(std::size_t pos) { DEBUG_ASSERT(pos == 0); }

  constexpr void flip() {}
  constexpr void flip(std::size_t /*unused*/) {}

  [[nodiscard]] constexpr auto count() const -> std::size_t { return 0; }
  [[nodiscard]] constexpr auto size() const -> std::size_t { return 0; }

  [[nodiscard]] constexpr auto all() const -> bool { return false; }
  [[nodiscard]] constexpr auto any() const -> bool { return false; }
  [[nodiscard]] constexpr auto none() const -> bool { return true; }

  [[nodiscard]] constexpr auto test(std::size_t pos) const -> bool {
    DEBUG_ASSERT(pos == 0);
    return false;
  }

  [[nodiscard]] constexpr auto is_eq(const Self& /*rhs*/) const -> bool { return true; }

  [[nodiscard]] constexpr auto leading_zeros() const -> std::size_t { return 0; }
  [[nodiscard]] constexpr auto leading_ones() const -> std::size_t { return 0; }
  [[nodiscard]] constexpr auto trailing_zeros() const -> std::size_t { return 0; }
  [[nodiscard]] constexpr auto trailing_ones() const -> std::size_t { return 0; }

  constexpr void sanitize() {}
  constexpr void data() {}
};

template <std::size_t N>
  requires(!std::is_same_v<typename decltype(smalles_n_bit_type<N>())::type, void>)
struct BitSetImpl<N> {
  using Self = BitSetImpl<N>;

  // NOLINTBEGIN(readability-identifier-naming)
  using value_type = decltype(smalles_n_bit_type<N>())::type;
  // NOLINTEND(readability-identifier-naming)

  constexpr BitSetImpl() = default;
  constexpr BitSetImpl(const Self&) = default;
  constexpr auto operator=(const Self&) -> Self& = default;
  constexpr BitSetImpl(Self&&) = default;
  constexpr auto operator=(Self&&) -> Self& = default;
  constexpr ~BitSetImpl() = default;

  template <std::unsigned_integral T>
    requires(bit_size_of<T> <= bit_size_of<value_type>)
  constexpr explicit BitSetImpl(T val) : set_{sanitize(val)} {}

  constexpr void bit_and_assign(const Self& rhs) { set_ &= rhs.set_; }
  constexpr void bit_or_assign(const Self& rhs) { set_ |= rhs.set_; }
  constexpr void bit_xor_assign(const Self& rhs) { set_ ^= rhs.set_; }
  constexpr void shl_assign(std::size_t shift) { set_ <<= shift; }
  constexpr void shr_assign(std::size_t shift) { set_ >>= shift; }

  constexpr void set() { set_ = mask; }
  constexpr void set(std::size_t pos) { set_ |= mask_bit(pos); }

  constexpr void reset() { set_ = 0; }
  constexpr void reset(std::size_t pos) { set_ &= ~mask_bit(pos); }

  constexpr void flip() { set_ = ~set_; }
  constexpr void flip(std::size_t pos) { set_ ^= mask_bit(pos); }

  [[nodiscard]] constexpr auto count() const -> std::size_t { return std::popcount(set_); }
  [[nodiscard]] constexpr auto size() const -> std::size_t { return N; }

  [[nodiscard]] constexpr auto all() const -> bool { return set_ == mask; }
  [[nodiscard]] constexpr auto any() const -> bool { return set_ != 0; }
  [[nodiscard]] constexpr auto none() const -> bool { return set_ == 0; }

  [[nodiscard]] constexpr auto test(std::size_t pos) const -> bool { return (set_ & mask_bit(pos)) != value_type{0}; }

  [[nodiscard]] constexpr auto is_eq(const Self& rhs) const -> bool { return set_ == rhs.set_; }

  [[nodiscard]] constexpr auto leading_zeros() const -> std::size_t { return std::countl_zero(set_); }
  [[nodiscard]] constexpr auto leading_ones() const -> std::size_t { return std::countl_one(set_); }
  [[nodiscard]] constexpr auto trailing_zeros() const -> std::size_t { return std::countr_zero(set_); }
  [[nodiscard]] constexpr auto trailing_ones() const -> std::size_t { return std::countr_one(set_); }

  constexpr void sanitize() { set_ = sanitize(set_); }

  [[nodiscard]] constexpr auto data() const -> value_type { return set_; }

 private:
  constexpr static value_type mask = ~(max_v<value_type> << N);

  [[nodiscard]] constexpr static auto sanitize(value_type val) -> value_type { return val & mask; }

  [[nodiscard]] constexpr static auto mask_bit(std::size_t pos) -> value_type { return value_type{1} << pos; }

  value_type set_{0};
};

template <std::size_t N>
  requires(std::same_as<typename decltype(smalles_n_bit_type<N>())::type, void>)
struct BitSetImpl<N> {
  using Self = BitSetImpl<N>;

  using Element = std::uintmax_t;

 private:
  [[nodiscard]] constexpr static auto nr_elements() -> std::size_t {
    constexpr auto element_bits = bit_size_of<Element>();
    return (N / element_bits) + (N % element_bits == 0 ? 0 : 1);
  }

 public:
  using Value = std::array<Element, nr_elements()>;

  constexpr BitSetImpl() = default;
  constexpr BitSetImpl(const BitSetImpl&) = default;
  constexpr auto operator=(const BitSetImpl&) -> BitSetImpl& = default;
  constexpr BitSetImpl(BitSetImpl&&) = default;
  constexpr auto operator=(BitSetImpl&&) -> BitSetImpl& = default;
  constexpr ~BitSetImpl() = default;

  template <std::unsigned_integral T>
    requires(bit_size_of<T>() <= bit_size_of<Element>())
  constexpr explicit BitSetImpl(T val) {
    // Note: No need to sanitize here, since we know that we have more than one element in the array, and this function
    // can only be called with a single element.
    set_[0] = static_cast<Element>(val);
  }

  constexpr void bit_and_assign(const Self& rhs) {
    for (auto i{0UZ}; i < set_.size(); ++i) set_[i] &= rhs.set_[i];
  }
  constexpr void bit_or_assign(const Self& rhs) {
    for (auto i{0UZ}; i < set_.size(); ++i) set_[i] |= rhs.set_[i];
  }
  constexpr void bit_xor_assign(const Self& rhs) {
    for (auto i{0UZ}; i < set_.size(); ++i) set_[i] ^= rhs.set_[i];
  }
  constexpr void shl_assign(std::size_t shift) {
    if (shift == 0) [[unlikely]]
      return;

    const auto elem_shift = shift / element_size;
    const auto offset = shift % element_size;

    if (offset == 0) {
      // Shift by whole elements
      for (auto i{set_.size() - 1}; i >= elem_shift; --i) set_[i] = set_[i - elem_shift];
    } else {
      // We have some left over bits to shift, so we need to combine the shifted elements
      const auto sub_offset = element_size - offset;
      for (auto i{set_.size() - 1}; i > elem_shift; --i) {
        set_[i] = (set_[i - elem_shift] << offset) | (set_[i - elem_shift - 1] >> sub_offset);
      }
      set_[elem_shift] = set_[0] << offset;
    }

    std::ranges::fill(set_ | std::views::take(elem_shift), Element{0});
  }
  constexpr void shr_assign(std::size_t shift) {
    if (shift == 0) [[unlikely]]
      return;

    const auto elem_shift = shift / element_size;
    const auto offset = shift % element_size;
    const auto limit = set_.size() - elem_shift - 1;

    if (offset == 0) {
      // Shift by whole elements
      for (auto i{0UZ}; i <= limit; ++i) set_[i] = set_[i + elem_shift];
    } else {
      // We have some left over bits to shift, so we need to combine the shifted elements
      const auto sub_offset = element_size - offset;
      for (auto i{0UZ}; i < limit; ++i) {
        set_[i] = (set_[i + elem_shift] >> offset) | (set_[i + elem_shift + 1] << sub_offset);
      }
      set_[limit] = set_.back() >> offset;
    }

    std::ranges::fill(set_ | std::views::drop(limit + 1), Element{0});
  }

  constexpr void set() { std::ranges::fill(set_, ~Element{0}); }
  constexpr void set(std::size_t pos) { element(pos) |= mask_bit(pos); }

  constexpr void reset() { std::ranges::fill(set_, Element{0}); }
  constexpr void reset(std::size_t pos) { element(pos) &= ~mask_bit(pos); }

  constexpr void flip() {
    for (auto& e : set_) e = ~e;
  }
  constexpr void flip(std::size_t pos) { element(pos) ^= mask_bit(pos); }

  [[nodiscard]] constexpr auto count() const -> std::size_t { return sum<std::popcount<Element>>(set_); }
  [[nodiscard]] constexpr auto size() const -> std::size_t { return N; }

  [[nodiscard]] constexpr auto all() const -> bool {
    constexpr auto is_set = [](Element e) { return e == ~Element{0}; };
    return std::ranges::all_of(set_ | std::views::take(set_.size() - 1), is_set) && (set_.back() == mask);
  }
  [[nodiscard]] constexpr auto any() const -> bool {
    return std::ranges::any_of(set_, [](Element e) { return e != Element{0}; });
  }
  [[nodiscard]] constexpr auto none() const -> bool {
    return std::ranges::all_of(set_, [](Element e) { return e == Element{0}; });
  }

  [[nodiscard]] constexpr auto test(std::size_t pos) const -> bool {
    return (element(pos) & mask_bit(pos)) != Element{0};
  }

  [[nodiscard]] constexpr auto is_eq(const Self& rhs) const -> bool { return set_ == rhs.set_; }

  [[nodiscard]] constexpr auto leading_zeros() const -> std::size_t { return sum<std::countl_zero<Element>>(set_); }
  [[nodiscard]] constexpr auto leading_ones() const -> std::size_t { return sum<std::countl_one<Element>>(set_); }
  [[nodiscard]] constexpr auto trailing_zeros() const -> std::size_t { return sum<std::countr_zero<Element>>(set_); }
  [[nodiscard]] constexpr auto trailing_ones() const -> std::size_t { return sum<std::countr_one<Element>>(set_); }

  constexpr void sanitize() {
    if constexpr (N % element_size != 0) set_.back() &= mask;
  }

  [[nodiscard]] constexpr auto data() const -> Value { return set_; }

 private:
  constexpr static auto element_size = bit_size_of<Element>();
  constexpr static Element mask = ~(max_v<Element> << (N % element_size));

  [[nodiscard]] constexpr static auto sanitize(Element val) -> Element {
    if constexpr (N % element_size != 0) val &= mask;
    return val;
  }

  [[nodiscard]] constexpr static auto mask_bit(std::size_t pos) -> Element {
    return Element{1} << (pos % element_size);
  }

  [[nodiscard]] constexpr static auto element_index(std::size_t pos) -> std::size_t { return pos / element_size; }

  template <auto Proj, typename R>
  [[nodiscard]] constexpr static auto sum(R&& range) -> std::size_t {
    return std::ranges::fold_left(range, 0UZ, [](std::size_t acc, auto&& elem) { return acc + Proj(elem); });
  }

  template <typename Self>
  [[nodiscard]] constexpr auto element(this Self& self, std::size_t pos) -> copy_const_t<Self, Element>& {
    return self.set_[element_index(pos)];
  }

  Value set_{};
};

}  // namespace detail

template <std::size_t N>
struct BitSet : private detail::BitSetImpl<N> {
  constexpr BitSet() = default;

  constexpr BitSet(const BitSet&) = default;
  constexpr auto operator=(const BitSet&) -> BitSet& = default;

  constexpr BitSet(BitSet&&) = default;
  constexpr auto operator=(BitSet&&) -> BitSet& = default;

  constexpr ~BitSet() = default;

  template <std::unsigned_integral T>
  constexpr explicit BitSet(T val) : detail::BitSetImpl<N>(val) {}

  constexpr auto operator&=(const BitSet& rhs) -> BitSet& {
    base().bit_and_assign(rhs);
    return *this;
  }
  constexpr auto operator|=(const BitSet& rhs) -> BitSet& {
    base().bit_or_assign(rhs);
    return *this;
  }
  constexpr auto operator^=(const BitSet& rhs) -> BitSet& {
    base().bit_xor_assign(rhs);
    return *this;
  }
  constexpr auto operator<<=(std::size_t shift) -> BitSet& {
    base().shl_assign(shift);
    base().sanitize();
    return *this;
  }
  constexpr auto operator>>=(std::size_t shift) -> BitSet& {
    if (shift < N) [[likely]] {
      base().shr_assign(shift);
    } else {
      base().reset();
    }
    return *this;
  }

  constexpr auto set() -> BitSet& {
    base().set();
    base().sanitize();
    return *this;
  }
  constexpr auto set(std::size_t pos) -> BitSet& {
    DEBUG_ASSERT(is_valid_pos(pos));
    base().set(pos);
    return *this;
  }

  constexpr auto reset() -> BitSet& {
    base().reset();
    return *this;
  }
  constexpr auto reset(std::size_t pos) -> BitSet& {
    DEBUG_ASSERT(is_valid_pos(pos));
    base().reset(pos);
    return *this;
  }

  constexpr auto flip() -> BitSet& {
    base().flip();
    base().sanitize();
    return *this;
  }
  constexpr auto flip(std::size_t pos) -> BitSet& {
    DEBUG_ASSERT(is_valid_pos(pos));
    base().flip(pos);
    return *this;
  }

  constexpr auto operator~() const -> BitSet { return BitSet{*this}.flip(); }

  [[nodiscard]] constexpr auto count() const -> std::size_t { return base().count(); }
  [[nodiscard]] constexpr auto size() const -> std::size_t { return base().size(); }
  [[nodiscard]] constexpr auto operator==(const BitSet& rhs) const -> bool { return base().is_eq(rhs.base()); }

  [[nodiscard]] constexpr auto test(std::size_t pos) const -> bool {
    DEBUG_ASSERT(is_valid_pos(pos));
    return base().test(pos);
  }
  [[nodiscard]] constexpr auto operator[](std::size_t pos) const -> bool { return test(pos); }

  [[nodiscard]] constexpr auto all() const -> bool { return base().all(); }
  [[nodiscard]] constexpr auto any() const -> bool { return base().any(); }
  [[nodiscard]] constexpr auto none() const -> bool { return base().none(); }

  [[nodiscard]] constexpr auto leading_zeros() const -> std::size_t { return base().leading_zeros(); }
  [[nodiscard]] constexpr auto leading_ones() const -> std::size_t { return base().leading_ones(); }
  [[nodiscard]] constexpr auto trailing_zeros() const -> std::size_t { return base().trailing_zeros(); }
  [[nodiscard]] constexpr auto trailing_ones() const -> std::size_t { return base().trailing_ones(); }

  [[nodiscard]] constexpr auto operator<<(std::size_t shift) -> BitSet { return BitSet{*this} <<= shift; }
  [[nodiscard]] constexpr auto operator>>(std::size_t shift) -> BitSet { return BitSet{*this} >>= shift; }

 private:
  [[nodiscard]] constexpr static auto is_valid_pos(std::size_t pos) -> bool { return pos < N; }

  using Base = detail::BitSetImpl<N>;

  [[nodiscard]] constexpr auto base(this auto& self) -> auto& { return static_cast<Base&>(self); }

  [[nodiscard]] constexpr auto data() -> decltype(auto) { return base().data(); }

  friend struct std::hash<BitSet>;
};

template <std::size_t N>
[[nodiscard]] constexpr auto operator&(const BitSet<N>& lhs, const BitSet<N>& rhs) -> BitSet<N> {
  return BitSet<N>{lhs} &= rhs;
}
template <std::size_t N>
[[nodiscard]] constexpr auto operator|(const BitSet<N>& lhs, const BitSet<N>& rhs) -> BitSet<N> {
  return BitSet<N>{lhs} |= rhs;
}
template <std::size_t N>
[[nodiscard]] constexpr auto operator^(const BitSet<N>& lhs, const BitSet<N>& rhs) -> BitSet<N> {
  return BitSet<N>{lhs} ^= rhs;
}

}  // namespace ctr

template <std::size_t N>
struct std::hash<ctr::BitSet<N>> {
  constexpr auto operator()(const ctr::BitSet<N>& set) const {
    using Data = decltype(set.data());
    return std::hash<Data>{}(set.data());
  }
};

template <>
struct std::hash<ctr::BitSet<0>> {
  constexpr auto operator()(const ctr::BitSet<0>& /*set*/) const { return 0; }
};
