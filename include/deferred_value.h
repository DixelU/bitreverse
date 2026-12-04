#ifndef DIXELU_BITREVERSE_DEFERRED_VALUE_H
#define DIXELU_BITREVERSE_DEFERRED_VALUE_H

#include <algorithm>
#include <any>
#include <array>
#include <functional>
#include <type_traits>
#include <unordered_set>
#include <utility>
#include <vector>

#include "counted_ptr.h"

namespace dixelu::bitreverse::details
{

// Different word widths and points can occur in the same DAG. Only defer()
// creates edges, pairing each operand's stored type with its typed operation.
struct deferred_node
{
	std::array<counted_ptr<deferred_node>, 3> operands{};
	std::function<std::any(const deferred_node&)> evaluate;
	mutable std::any value;

	void materialize() const
	{
		if (value.has_value()) return;
		std::vector<const deferred_node*> stack{this};
		while (!stack.empty())
		{
			const auto* node = stack.back();
			const auto missing = std::ranges::find_if(node->operands, [](const auto& child)
			{
				return child && !child->value.has_value();
			});
			if (missing != node->operands.end())
			{
				stack.push_back(missing->get());
				continue;
			}
			node->value = node->evaluate(*node);
			stack.pop_back();
		}
	}
};

template<class T>
struct deferred_value
{
	counted_ptr<deferred_node> root;

	static deferred_value leaf(T value)
	{
		auto node = make_counted<deferred_node>();
		node->value = std::move(value);
		return {std::move(node)};
	}

	const T& materialize() const
	{
		root->materialize();
		return std::any_cast<const T&>(root->value);
	}

	size_t node_count() const
	{
		if (!root) return 0;
		std::unordered_set<const deferred_node*> seen;
		std::vector<const deferred_node*> stack{root.get()};
		while (!stack.empty())
		{
			const auto* node = stack.back();
			stack.pop_back();
			if (!seen.insert(node).second) continue;
			for (const auto& child : node->operands)
				if (child) stack.push_back(child.get());
		}
		return seen.size();
	}
};

template<class Function, class... T>
auto defer(Function function, const deferred_value<T>&... operands)
{
	static_assert(sizeof...(T) <= 3);
	using result_type = std::invoke_result_t<Function, const T&...>;
	auto node = make_counted<deferred_node>();
	node->operands = {operands.root...};
	node->evaluate = [function = std::move(function)](const deferred_node& operation) -> std::any
	{
		return [&]<size_t... I>(std::index_sequence<I...>)
		{
			return function(std::any_cast<const T&>(operation.operands[I]->value)...);
		}(std::index_sequence_for<T...>{});
	};
	return deferred_value<result_type>{std::move(node)};
}

} // namespace dixelu::bitreverse::details

#endif // DIXELU_BITREVERSE_DEFERRED_VALUE_H
