#include "circuit_metrics.h"
#include "deferred_point.h"
#include "md5.h"
#include "timing.h"

#include <iomanip>
#include <iostream>

namespace br = dixelu::bitreverse;

namespace
{
void md5_shape(size_t bytes, size_t unknown_bits)
{
	std::vector<br::itu8> inputs(bytes, br::itu8('a'));
	for (size_t bit = 0; bit < unknown_bits; ++bit)
		inputs[bit / 8].bits[7 - bit % 8] = br::unknown;
	const std::vector<br::word_tracker<8>> words(inputs.begin(), inputs.end());

	auto start = support::clock::now();
	const auto eager = br::hash::md5(inputs);
	const auto eager_ms = support::milliseconds_since(start);

	const auto& bit_pool = dixelu::details::counted_control_block_pool<br::details::bitstate>();
	const auto live_bits = bit_pool.get_statistics().live;
	start = support::clock::now();
	const auto digest = br::hash::md5(words);
	const auto record_ms = support::milliseconds_since(start);
	const auto new_bits = bit_pool.get_statistics().live - live_bits;
	const auto records = digest.node_count();

	start = support::clock::now();
	const auto lowered = digest.materialize();
	const auto lower_ms = support::milliseconds_since(start);
	std::cout << bytes << ',' << unknown_bits << ',' << br::measure_circuit(eager).nodes
		<< ',' << records << ',' << new_bits << ',' << br::measure_circuit(lowered).nodes << ','
		<< eager_ms << ',' << record_ms << ',' << lower_ms << '\n';
}
}

int main()
{
	std::cout << std::fixed << std::setprecision(3)
		<< "md5_bytes,unknown_bits,eager_bit_nodes,deferred_nodes,new_live_bit_nodes,lowered_bit_nodes,eager_ms,record_ms,lower_ms\n";
	md5_shape(55, 0);
	md5_shape(55, 1);
	md5_shape(55, 440);
	md5_shape(64, 512);

	const br::word_tracker<256> scalar = br::unknown;
	const auto& base = br::Secp256k1<256>::G;
	std::cout << "curve_scalar,forward_nodes\n"
		<< "zero," << br::ec_multiply(br::word_tracker<256>(0), base).node_count() << '\n'
		<< "one_unknown_bit," << br::ec_multiply(scalar & 1, base).node_count() << '\n'
		<< "256_unknown_bits," << br::ec_multiply(scalar, base).node_count() << '\n';
}
