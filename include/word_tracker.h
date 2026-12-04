#ifndef DIXELU_BITREVERSE_WORD_TRACKER_H
#define DIXELU_BITREVERSE_WORD_TRACKER_H

#include <bit>
#include <bitset>
#include <cstdint>
#include <limits>

#include "bitreverse.h"
#include "deferred_value.h"

namespace dixelu::bitreverse
{
namespace details
{

template<size_t N>
struct word_bits
{
	std::bitset<N> zero, one; // Disjoint masks, numbered from the LSB.

	bool complete() const { return (zero | one).all(); }

	void apply(int_tracker<N>& word) const
	{
		for (size_t i = 0; i < N; ++i)
			if (zero[i] || one[i]) word.bits[N - 1 - i] = one.test(i);
	}
};

template<size_t To, size_t From>
std::bitset<To> resize_mask(const std::bitset<From>& bits)
{
	if constexpr (From <= std::numeric_limits<unsigned long long>::digits)
		return std::bitset<To>(bits.to_ullong());
	std::bitset<To> result;
	for (size_t i = 0; i < std::min(To, From); ++i) result[i] = bits[i];
	return result;
}

// The carry is monotone in both operand bits and the incoming carry. Running
// its lower and upper bounds also recovers known bits above an unknown carry
// when a later column generates or kills it.
template<size_t N>
word_bits<N> sum_bits(const word_bits<N>& a, const word_bits<N>& b, bool carry_in)
{
	const auto a_known = a.zero | a.one, b_known = b.zero | b.one;
	if (a_known.none() || b_known.none()) return {};
	if constexpr (N <= std::numeric_limits<unsigned long long>::digits)
		if (a_known.all() && b_known.all())
		{
			const std::bitset<N> value(a.one.to_ullong() + b.one.to_ullong() + carry_in);
			return {~value, value};
		}

	word_bits<N> sum;
	bool low = carry_in, high = carry_in;
	const auto carry = [](bool x, bool y, bool c) { return (x && y) || ((x || y) && c); };
	for (size_t i = 0; i < N; ++i)
	{
		if (a_known[i] && b_known[i] && low == high)
		{
			const bool value = a.one[i] ^ b.one[i] ^ low;
			(value ? sum.one : sum.zero).set(i);
		}
		low = carry(a.one[i], b.one[i], low);
		high = carry(!a.zero[i], !b.zero[i], high);
	}
	return sum;
}

} // namespace details

template<size_t N> class deferred_point;

template<size_t N>
class word_tracker
{
	static_assert(N > 0);
	template<size_t> friend class word_tracker;
	template<size_t> friend class deferred_point;
	using eager = int_tracker<N>;
	using mask = std::bitset<N>;
	using facts = details::word_bits<N>;
	using expression_type = details::deferred_value<eager>;

	facts bits_;
	expression_type expression_;

	explicit word_tracker(mask literal) : bits_{~literal, literal} {}
	word_tracker(facts bits, expression_type expression) :
		bits_(bits), expression_(std::move(expression)) {}

	static eager literal_value(const mask& ones)
	{
		if constexpr (N <= std::numeric_limits<unsigned long long>::digits)
			return eager(ones.to_ullong());
		eager result;
		for (size_t i = 0; i < N; ++i)
			if (ones[i]) result.bits[N - 1 - i] = true;
		return result;
	}

	expression_type expression() const
	{
		if (expression_.root) return expression_;
		return details::defer([ones = bits_.one] { return literal_value(ones); });
	}

	template<class Function, size_t... Widths>
	static word_tracker operation(facts bits, Function function, const word_tracker<Widths>&... operands)
	{
		if (bits.complete()) return word_tracker(bits.one);
		if ((bits.zero | bits.one).none())
			return {bits, details::defer(function, operands.expression()...)};
		return {bits, details::defer([function, bits](const int_tracker<Widths>&... values)
		{
			auto result = function(values...);
			bits.apply(result);
			return result;
		}, operands.expression()...)};
	}

	bool same_expression(const word_tracker& rhs) const
	{
		return expression_.root && expression_.root == rhs.expression_.root;
	}

	size_t trailing_zeros() const
	{
		size_t i = 0;
		while (i < N && bits_.zero[i]) ++i;
		return i;
	}

	word_tracker barrel_shift(const word_tracker& count, bool left) const
	{
		word_tracker result = *this;
		constexpr size_t stages = std::bit_width(N - 1);
		for (size_t i = 0; i < stages; ++i)
		{
			const auto bit = count.bit_msb(N - 1 - i);
			if (bit.is_constant(0)) continue;
			const auto amount = size_t{1} << i;
			const auto shifted = left ? result << amount : result >> amount;
			result = select(bit, shifted, result);
		}
		return result;
	}

public:
	word_tracker(std::uintmax_t value = 0) : word_tracker(mask(value)) {}
	word_tracker(unknown_t) : word_tracker(eager(unknown)) {}

	// Keep the original leaves so models and checkpoint facts refer to the
	// same variables even across separate calls to materialize().
	word_tracker(eager value)
	{
		for (size_t i = 0; i < N; ++i)
		{
			const auto& bit = value.bits[N - 1 - i];
			if (bit.is_constant())
				(bit.bit_state->state ? bits_.one : bits_.zero).set(i);
		}
		if (!bits_.complete()) expression_ = expression_type::leaf(std::move(value));
	}

	template<size_t M>
	word_tracker(const word_tracker<M>& source)
	{
		const facts bits{~details::resize_mask<N>(~source.bits_.zero), details::resize_mask<N>(source.bits_.one)};
		*this = operation(bits, [](const int_tracker<M>& value) { return eager(value); }, source);
	}

	const mask& known_zero() const { return bits_.zero; }
	const mask& known_one() const { return bits_.one; }
	bool is_constant() const { return !expression_.root; }
	bool is_constant(std::uintmax_t value) const { return is_constant() && bits_.one == mask(value); }
	size_t node_count() const { return expression_.node_count(); }
	eager materialize() const
	{
		if (!expression_.root) return literal_value(bits_.one);
		return expression_.materialize();
	}

	word_tracker<1> bit_msb(size_t index) const
	{
		if (index >= N) throw std::out_of_range("word_tracker bit index");
		const auto i = N - 1 - index;
		if (bits_.zero[i] || bits_.one[i]) return bits_.one.test(i);
		return word_tracker<1>::operation({}, [index](const eager& value)
		{
			return int_tracker<1>(value.bits[index]);
		}, *this);
	}

	word_tracker operator~() const
	{
		return operation({bits_.one, bits_.zero}, std::bit_not<>{}, *this);
	}

	word_tracker operator&(const word_tracker& rhs) const
	{
		if (same_expression(rhs) || rhs.bits_.one.all()) return *this;
		if (bits_.one.all()) return rhs;
		return operation({bits_.zero | rhs.bits_.zero, bits_.one & rhs.bits_.one}, std::bit_and<>{}, *this, rhs);
	}

	word_tracker operator|(const word_tracker& rhs) const
	{
		if (same_expression(rhs) || rhs.bits_.zero.all()) return *this;
		if (bits_.zero.all()) return rhs;
		return operation({bits_.zero & rhs.bits_.zero, bits_.one | rhs.bits_.one}, std::bit_or<>{}, *this, rhs);
	}

	word_tracker operator^(const word_tracker& rhs) const
	{
		if (same_expression(rhs)) return 0;
		if (bits_.zero.all()) return rhs;
		if (rhs.bits_.zero.all()) return *this;
		return operation({(bits_.zero & rhs.bits_.zero) | (bits_.one & rhs.bits_.one),
			(bits_.zero & rhs.bits_.one) | (bits_.one & rhs.bits_.zero)}, std::bit_xor<>{}, *this, rhs);
	}

	word_tracker operator<<(size_t amount) const
	{
		if (!amount) return *this;
		return operation({~((~bits_.zero) << amount), bits_.one << amount},
			[amount](const eager& value) { return value << amount; }, *this);
	}

	word_tracker operator>>(size_t amount) const
	{
		if (!amount) return *this;
		return operation({~((~bits_.zero) >> amount), bits_.one >> amount},
			[amount](const eager& value) { return value >> amount; }, *this);
	}

	word_tracker operator<<(const word_tracker& count) const { return barrel_shift(count, true); }
	word_tracker operator>>(const word_tracker& count) const { return barrel_shift(count, false); }

	word_tracker operator+(const word_tracker& rhs) const
	{
		if (same_expression(rhs)) return *this << 1;
		if (bits_.zero.all()) return rhs;
		if (rhs.bits_.zero.all()) return *this;
		return operation(details::sum_bits(bits_, rhs.bits_, false), std::plus<>{}, *this, rhs);
	}

	word_tracker operator-(const word_tracker& rhs) const
	{
		if (same_expression(rhs)) return 0;
		if (rhs.bits_.zero.all()) return *this;
		return operation(details::sum_bits(bits_, {rhs.bits_.one, rhs.bits_.zero}, true),
			std::minus<>{}, *this, rhs);
	}

	word_tracker operator-() const { return word_tracker(0) - *this; }

	word_tracker operator*(const word_tracker& rhs) const
	{
		if (is_constant(0) || rhs.is_constant(0)) return 0;
		const auto a = trailing_zeros(), b = rhs.trailing_zeros();
		if (is_constant() && bits_.one.count() == 1) return rhs << a;
		if (rhs.is_constant() && rhs.bits_.one.count() == 1) return *this << b;
		if (is_constant() && rhs.is_constant()) return word_tracker(materialize() * rhs.materialize());
		if (a >= N - b) return 0;
		facts bits{~(~mask{} << (a + b)), {}};
		if (bits_.one[a] && rhs.bits_.one[b]) bits.one.set(a + b);
		return operation(bits, std::multiplies<>{}, *this, rhs);
	}

	word_tracker operator/(const word_tracker& rhs) const
	{
		if (rhs.is_constant(0)) return word_tracker(~mask{});
		if (rhs.is_constant() && rhs.bits_.one.count() == 1) return *this >> rhs.trailing_zeros();
		if (is_constant() && rhs.is_constant()) return word_tracker(materialize() / rhs.materialize());
		if (is_constant(0) && rhs.bits_.one.any()) return 0;
		return operation({}, std::divides<>{}, *this, rhs);
	}

	word_tracker operator%(const word_tracker& rhs) const
	{
		if (rhs.is_constant(0) || is_constant(0)) return *this;
		if (rhs.is_constant() && rhs.bits_.one.count() == 1)
			return *this & word_tracker(~(~mask{} << rhs.trailing_zeros()));
		if (is_constant() && rhs.is_constant()) return word_tracker(materialize() % rhs.materialize());
		facts bits;
		if (rhs.bits_.one.any())
			for (size_t i = N; i && rhs.bits_.zero[i - 1]; --i) bits.zero.set(i - 1);
		return operation(bits, std::modulus<>{}, *this, rhs);
	}

	static word_tracker select(const word_tracker<1>& condition, const word_tracker& yes, const word_tracker& no)
	{
		if (condition.is_constant()) return condition.is_constant(1) ? yes : no;
		if (yes.same_expression(no)) return yes;
		return operation({yes.bits_.zero & no.bits_.zero, yes.bits_.one & no.bits_.one},
			[](const int_tracker<1>& bit, const eager& a, const eager& b)
			{
				return if_then_else(bit.bits.front(), a, b);
			}, condition, yes, no);
	}

	static word_tracker<1> are_equal(const word_tracker& lhs, const word_tracker& rhs)
	{
		if (((lhs.bits_.zero & rhs.bits_.one) | (lhs.bits_.one & rhs.bits_.zero)).any()) return 0;
		if (lhs.same_expression(rhs) || (lhs.is_constant() && rhs.is_constant())) return 1;
		return word_tracker<1>::operation({}, [](const eager& a, const eager& b)
		{
			return int_tracker<1>(!differs(a, b));
		}, lhs, rhs);
	}

	word_tracker<1> operator!() const { return are_equal(*this, 0); }

	word_tracker& operator&=(const word_tracker& rhs) { return *this = *this & rhs; }
	word_tracker& operator|=(const word_tracker& rhs) { return *this = *this | rhs; }
	word_tracker& operator^=(const word_tracker& rhs) { return *this = *this ^ rhs; }
	word_tracker& operator+=(const word_tracker& rhs) { return *this = *this + rhs; }
	word_tracker& operator-=(const word_tracker& rhs) { return *this = *this - rhs; }
	word_tracker& operator*=(const word_tracker& rhs) { return *this = *this * rhs; }
	word_tracker& operator<<=(size_t amount) { return *this = *this << amount; }
	word_tracker& operator>>=(size_t amount) { return *this = *this >> amount; }
	word_tracker& operator<<=(const word_tracker& count) { return *this = *this << count; }
	word_tracker& operator>>=(const word_tracker& count) { return *this = *this >> count; }
};

template<size_t N>
word_tracker<N> if_then_else(const word_tracker<1>& condition, const word_tracker<N>& yes, const word_tracker<N>& no)
{
	return word_tracker<N>::select(condition, yes, no);
}

template<size_t N, class... Args>
auto assert_equality(const word_tracker<N>& lhs, const std::type_identity_t<word_tracker<N>>& rhs, Args&&... args)
{
	const auto match = word_tracker<N>::are_equal(lhs, rhs).materialize();
	return assert_equality(match.bits.front(), bit_tracker(true), std::forward<Args>(args)...);
}

template<size_t N>
void assign_assert_result(word_tracker<N>& input, const std::map<const counted_ptr<details::bitstate>, bool>& assignments)
{
	auto bits = input.materialize();
	assign_assert_result(bits, assignments);
	input = word_tracker<N>(std::move(bits));
}

} // namespace dixelu::bitreverse

#endif // DIXELU_BITREVERSE_WORD_TRACKER_H
