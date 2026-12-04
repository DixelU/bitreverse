#include "md5.h"
#include "partial_assert.h"
#include "test_support.h"
#include "text.h"

namespace br = dixelu::bitreverse;
using test::require;

namespace
{
using word = br::word_tracker<3>;
using eager = br::int_tracker<3>;

// Ternary digits denote unknown, known zero and known one respectively.
eager pattern(unsigned code)
{
	eager result;
	for (auto& bit : result.bits)
	{
		const unsigned digit = code % 3;
		bit = digit ? br::bit_tracker(digit == 2) : br::bit_tracker(br::unknown);
		code /= 3;
	}
	return result;
}

bool admits(const word& input, unsigned value)
{
	return (value & input.known_zero().to_ulong()) == 0 && ((~value) & input.known_one().to_ulong()) == 0;
}

void assign_unknowns(test::evaluator& eval, const eager& input, unsigned value)
{
	for (size_t i = 0; i < 3; ++i)
		if (!input.bits[2 - i].is_constant())
			eval.assign(input.bits[2 - i], (value >> i) & 1);
}

void known_bits_and_lowering()
{
	for (unsigned lhs_pattern = 0; lhs_pattern < 27; ++lhs_pattern)
	for (unsigned rhs_pattern = 0; rhs_pattern < 27; ++rhs_pattern)
	{
		const auto lhs = pattern(lhs_pattern), rhs = pattern(rhs_pattern);
		const word a(lhs), b(rhs);
		const auto condition = a.bit_msb(2);
		const std::array outputs{a & b, a | b, a ^ b, a + b, a - b, a * b, a / b, a % b,
			~a, a << 1, a >> 1, br::if_then_else(condition, a, b), a << b, a >> b};
		std::vector<br::bit_tracker> roots(lhs.bits.begin(), lhs.bits.end());
		roots.insert(roots.end(), rhs.bits.begin(), rhs.bits.end());
		std::vector<eager> lowered;
		for (const auto& output : outputs)
		{
			require((output.known_zero() & output.known_one()).none(), "contradictory masks");
			lowered.push_back(output.materialize());
			roots.insert(roots.end(), lowered.back().bits.begin(), lowered.back().bits.end());
		}
		test::evaluator eval(roots);
		std::array<unsigned, outputs.size()> always_zero, always_one;
		always_zero.fill(7);
		always_one.fill(7);
		for (unsigned x = 0; x < 8; ++x)
		for (unsigned y = 0; y < 8; ++y)
		{
			if (!admits(a, x) || !admits(b, y)) continue;
			eval.reset();
			assign_unknowns(eval, lhs, x);
			assign_unknowns(eval, rhs, y);
			eval.evaluate();
			const std::array expected{x & y, x | y, x ^ y, x + y, x - y, x * y, y ? x / y : 7u,
				y ? x % y : x, ~x, x << 1, x >> 1, (x & 1) ? x : y, x << (y & 3), x >> (y & 3)};
			for (size_t i = 0; i < outputs.size(); ++i)
			{
				const unsigned value = expected[i] & 7;
				require(admits(outputs[i], value), "unsound forward known bit");
				require(eval.word(lowered[i]) == value, "lowered word disagrees with native arithmetic");
				always_zero[i] &= ~value;
				always_one[i] &= value;
			}
		}
		// For independent ternary operands the Boolean and carry transfer
		// functions can report every forced output bit.
		for (size_t i = 0; i < 5; ++i)
			require(outputs[i].known_zero() == always_zero[i] && outputs[i].known_one() == always_one[i],
				"missed known Boolean or addition/subtraction bit");
	}
}

void widths_and_sharing()
{
	const br::word_tracker<65> x = br::unknown;
	const br::word_tracker<129> wide(x);
	require(wide.known_zero().count() == 64 && wide.known_zero()[128], "widening must fill high bits");
	const auto shifted = (wide << 64) | 3;
	require(shifted.bit_msb(0).materialize().bits[0].bit_state == x.materialize().bits[0].bit_state,
		"shift across a limb lost the original variable");
	require(br::word_tracker<64>(shifted).is_constant(3), "narrowing failed to discard unknown bits");
	require((wide << 129).is_constant(0) && (wide >> 999).is_constant(0), "overshift must be zero");
	test::require_throws<std::out_of_range>([&] { (void)x.bit_msb(65); }, "invalid bit index accepted");

	const br::word_tracker<8> input = br::unknown;
	const auto high = input & 0xf0;
	const auto total = (high | 3) + 4;
	require((total & 15).node_count() == 0 && (total & 15).is_constant(7), "known nibble must drop its DAG");
	require((total ^ total).is_constant(0), "shared word should cancel");
	require(br::word_tracker<8>::are_equal(total, total).is_constant(1), "equality should fold shared words");
	const auto shared = total.materialize();
	const auto second_use = total.materialize();
	require(shared.bits[0].bit_state == second_use.bits[0].bit_state, "materialization rebuilt a shared node");

	br::word_tracker<1> chain = br::unknown;
	for (size_t i = 0; i < 20000; ++i) chain = ~chain;
	require(chain.node_count() == 20001 && !chain.materialize().bits[0].is_constant(),
		"deep word trace must lower iteratively");
}

void equality_and_checkpoints()
{
	const br::word_tracker<8> x = br::unknown;
	const auto input = x.materialize();
	const auto models = br::assert_equality(x + 9, 14, true);
	require(models.size() == 1, "expected one model");
	auto recovered = input;
	br::assign_assert_result(recovered, models.begin()->assignments);
	require(test::to_integer(recovered) == 5, "equality model must use original leaves");
	auto recovered_word = x;
	br::assign_assert_result(recovered_word, models.begin()->assignments);
	require(recovered_word.is_constant(5), "assigning a word input must refresh its known bits");
	br::solver_statistics stats;
	size_t callbacks = 0;
	br::assert_equality(x & 15, 3, test::cdcl, [&](const auto&) { ++callbacks; return false; }, &stats);
	require(callbacks == 1 && stats.solutions == 1, "streaming overload lost options or callback");
	test::require_throws<br::unsatisfiable>([&] { br::assert_equality(x | 1, 0); }, "known mismatch accepted");

	br::partial_assert_context context;
	context.partial_assert(x & 15, 3);
	const auto simplified = context.simplify(x);
	const auto words = context.simplify(std::vector{x, x & 15});
	require(words[0].known_one() == simplified.known_one() && words[1].is_constant(3),
		"vector checkpoint must share the same facts");
	require(((simplified + 1) & 15).is_constant(4) && (x & 15).known_one().none(),
		"checkpoint should feed known bits forward only in its context");
	context.partial_assert(simplified + 1, 0x34);
	const std::vector<br::bit_tracker> inputs(input.bits.begin(), input.bits.end());
	require(context.solve(inputs, [&](const auto& model)
	{
		auto found = input;
		br::assign_assert_result(found, model.assignments);
		require(test::to_integer(found) == 0x33, "checkpoint lost the original requirement");
		return true;
	}, 0) == 1, "expected one checkpoint model");
}

void md5_forward()
{
	for (const auto& [length, expected] : {std::pair{55u, "ef1772b6dff9a122358552954ad0df65"},
		std::pair{64u, "014842d480b571495a4a0363793f7367"}})
	{
		std::vector<br::word_tracker<8>> message(length, br::word_tracker<8>('a'));
		const auto concrete = br::hash::md5(message);
		require(concrete.node_count() == 0 &&
			support::to_hex_number(test::constant_bits(test::lsb_first(concrete.materialize()))) == expected,
			"fully known MD5 must fold to the reference digest");
		for (auto& byte : message) byte = br::unknown;
		const auto& bit_pool = dixelu::details::counted_control_block_pool<br::details::bitstate>();
		const auto live_bits = bit_pool.get_statistics().live;
		const auto digest = br::hash::md5(message);
		require(bit_pool.get_statistics().live == live_bits, "recording MD5 retained Boolean gates");
		require(digest.node_count() > 0 && digest.node_count() < 3000, "expected a word-sized MD5 trace");
		const auto output = digest.materialize();
		std::vector<br::bit_tracker> roots(output.bits.begin(), output.bits.end());
		std::vector<br::itu8> inputs;
		for (const auto& byte : message)
		{
			inputs.push_back(byte.materialize());
			roots.insert(roots.end(), inputs.back().bits.begin(), inputs.back().bits.end());
		}
		test::evaluator eval(roots);
		for (const auto& byte : inputs) eval.assign(byte, 'a');
		eval.evaluate();
		std::vector<bool> bits;
		for (const auto& bit : test::lsb_first(output)) bits.push_back(eval.bit(bit));
		require(support::to_hex_number(bits) == expected, "lowered MD5 disagrees with published vector");
	}
}
}

int main()
{
	return test::run("word_tracker", {{"known_bits_and_lowering", known_bits_and_lowering},
		{"widths_and_sharing", widths_and_sharing}, {"equality_and_checkpoints", equality_and_checkpoints},
		{"md5_forward", md5_forward}});
}
