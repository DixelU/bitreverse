#ifndef DIXELU_BITREVERSE_DEFERRED_POINT_H
#define DIXELU_BITREVERSE_DEFERRED_POINT_H

#include "multiplication_reversal.h"
#include "word_tracker.h"

namespace dixelu::bitreverse
{

template<size_t N>
class deferred_point
{
	using point = ECPoint<N>;
	using expression = details::deferred_value<point>;
	expression value_;
	bool known_infinity_;

	explicit deferred_point(expression value, bool known_infinity = false) :
		value_(std::move(value)), known_infinity_(known_infinity) {}

	static deferred_point select(const word_tracker<1>& bit, const deferred_point& yes, const deferred_point& no)
	{
		if (bit.is_constant()) return bit.is_constant(1) ? yes : no;
		if (yes.value_.root == no.value_.root) return yes;
		return deferred_point(details::defer([](const int_tracker<1>& condition, const point& a, const point& b)
		{
			return bitreverse::select_point(condition.bits.front(), a, b);
		}, bit.expression(), yes.value_, no.value_), yes.known_infinity_ && no.known_infinity_);
	}

public:
	deferred_point(const point& value) :
		value_(expression::leaf(value)), known_infinity_(value.is_infinity.is_constant(true)) {}

	size_t node_count() const { return value_.node_count(); }
	point materialize() const { return value_.materialize(); }

	friend deferred_point ec_add(const deferred_point& a, const deferred_point& b)
	{
		if (a.known_infinity_) return b;
		if (b.known_infinity_) return a;
		return deferred_point(details::defer([](const point& p, const point& q) { return bitreverse::ec_add(p, q); },
			a.value_, b.value_));
	}

	friend deferred_point ec_double(const deferred_point& a)
	{
		if (a.known_infinity_) return deferred_point(point{.is_infinity = true});
		return deferred_point(details::defer([](const point& p) { return bitreverse::ec_double(p); }, a.value_));
	}

	friend deferred_point select_point(const word_tracker<1>& bit, const deferred_point& yes, const deferred_point& no)
	{
		return select(bit, yes, no);
	}

	word_tracker<1> operator==(const deferred_point& rhs) const
	{
		if (value_.root == rhs.value_.root || (known_infinity_ && rhs.known_infinity_)) return 1;
		return word_tracker<1>({}, details::defer([](const point& a, const point& b)
		{
			return int_tracker<1>(a == b);
		}, value_, rhs.value_));
	}
};

template<size_t N>
deferred_point<N> ec_multiply(const word_tracker<N>& scalar, deferred_point<N> base)
{
	return details::ec_double_and_add<N>(deferred_point<N>(ECPoint<N>{.is_infinity = true}), std::move(base),
		[&](size_t i) { return scalar.bit_msb(i); });
}

template<size_t N>
deferred_point<N> ec_multiply(const word_tracker<N>& scalar, const ECPoint<N>& base)
{
	return ec_multiply(scalar, deferred_point<N>(base));
}

} // namespace dixelu::bitreverse

#endif // DIXELU_BITREVERSE_DEFERRED_POINT_H
