module transform

import v.flat
import v.types

fn test_shared_region_checks_space_in_each_array_before_lowering() {
	item := FnWorkItem{ cost: 30 }
	room := 2 * item.cost + 1024
	mut a := flat.FlatAst.new()
	a.nodes = []flat.Node{len: 3, cap: 3 + room}
	a.children = []flat.NodeId{len: 5, cap: 5 + room}
	tc := types.TypeChecker.new(&a)
	t := new_transformer(mut a, &tc, map[string]bool{})
	a.nodes.flags.set(.nogrow)
	a.children.flags.set(.nogrow)
	assert t.item_fits_region(item)
	a.children << flat.empty_node
	assert !t.item_fits_region(item)
	a.children.delete_last()
	a.nodes << flat.Node{}
	assert !t.item_fits_region(item)
	a.nodes.flags.clear(.nogrow)
	a.children.flags.clear(.nogrow)
	assert t.item_fits_region(item)
}

// cost_only_starts is the partition used before margins: each region its cost share of the pool.
fn cost_only_starts(base int, pool int, costs []i64, floor i64) []int {
	mut total := i64(0)
	for c in costs {
		total += c + floor
	}
	if total <= 0 {
		total = 1
	}
	mut starts := []int{len: costs.len + 1}
	starts[0] = base
	mut acc := i64(0)
	for i, c in costs {
		acc += c + floor
		starts[i + 1] = base + int(i64(pool) * acc / total)
	}
	return starts
}

fn test_each_region_gets_its_margin_and_a_cost_share_of_the_rest() {
	costs := [i64(100), 300, 600]
	margins := [i64(50), 20, 30]
	starts := shared_region_starts(1000, 10_000, costs, margins, 0)
	// rest = 10000 - 100 = 9900, shared 1:3:6
	assert starts == [1000, 1000 + 50 + 990, 1000 + 70 + 3960, 1000 + 100 + 9900], starts.str()
}

fn test_the_floor_is_added_to_every_cost_share() {
	starts := shared_region_starts(0, 1_000, [i64(0), 100], [i64(10), 10], 50)
	// rest = 980, shared 50:150
	assert starts == [0, 10 + 245, 20 + 980], starts.str()
}

fn test_margins_over_half_the_pool_are_dropped() {
	costs := [i64(100), 300, 600]
	over := shared_region_starts(7, 1_000, costs, [i64(400), 50, 51], 0)
	assert over == cost_only_starts(7, 1_000, costs, 0), over.str()
	half := shared_region_starts(7, 1_000, costs, [i64(400), 50, 50], 0)
	assert half == [7, 7 + 400 + 50, 7 + 450 + 200, 7 + 500 + 500], half.str()
}

fn test_a_pool_of_zero_or_less_gives_the_cost_only_partition() {
	for pool in [0, -5] {
		starts := shared_region_starts(3, pool, [i64(10), 20], [i64(1), 1], 0)
		assert starts == cost_only_starts(3, pool, [i64(10), 20], 0), '${pool}: ${starts}'
	}
}

fn test_zero_costs_share_the_rest_without_dividing_by_zero() {
	starts := shared_region_starts(0, 100, [i64(0), 0], [i64(10), 20], 0)
	assert starts == [0, 10, 30], starts.str()
}
