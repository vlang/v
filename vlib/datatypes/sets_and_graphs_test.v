module datatypes

import hash

fn hash_func(s string) u32 {
	val64 := hash.sum64_string(s, 0x12345678)
	return u32(val64)
}

fn test_bloom_filter_fast() {
	mut b := new_bloom_filter_fast[string](hash_func)
	b.add('hello world')
	b.add('v is awesome')
	b.add('power by v')
	assert b.exists('hello world') == true
	assert b.exists('v is awesome') == true
	assert b.exists('power by v') == true
	assert b.exists('my world') == false
}

fn test_bloom_filter_fast_normal() {
	mut b := new_bloom_filter[string](hash_func, 65536, 16) or { panic(err) }
	b.add('hello world')
	b.add('v is awesome')
	b.add('power by v')
	assert b.exists('hello world') == true
	assert b.exists('v is awesome') == true
	assert b.exists('power by v') == true
	assert b.exists('my world') == false
}

fn test_bloom_filter_false_positive() {
	// every `add` will set 8 bits in the table(total length = 16), so overflow very quickly
	mut b := new_bloom_filter[string](hash_func, 16, 8) or { panic(err) }
	b.add('hello world')
	b.add('v is awesome')
	b.add('power by v')
	assert b.exists('hello world') == true
	assert b.exists('v is awesome') == true
	assert b.exists('power by v') == true
	b.table = [u8(0xff), 0xff]
	assert b.exists('his world') == true // false positive
}

fn test_bloom_filter_fast_union_intersection() {
	mut a := new_bloom_filter_fast[string](hash_func)
	mut b := new_bloom_filter_fast[string](hash_func)

	a.add('power by v')
	a.add('silly c')
	a.add('super rust')

	b.add('hello world')
	b.add('v is awesome')
	b.add('power by v')

	assert a.exists('power by v') == true
	assert a.exists('silly c') == true
	assert a.exists('super rust') == true
	assert a.exists('power c++') == false

	assert b.exists('hello world') == true
	assert b.exists('v is awesome') == true
	assert b.exists('power by v') == true
	assert b.exists('my world') == false

	// a || b test
	mut c := a.@union(b) or { panic(err) }
	assert c.exists('silly c') == true
	assert c.exists('super rust') == true
	assert c.exists('power c++') == false
	assert c.exists('hello world') == true
	assert c.exists('v is awesome') == true
	assert c.exists('power by v') == true
	assert c.exists('my world') == false

	// a && b test
	mut d := a.intersection(b) or { panic(err) }
	assert d.exists('silly c') == false
	assert d.exists('super rust') == false
	assert d.exists('power c++') == false
	assert d.exists('hello world') == false
	assert d.exists('v is awesome') == false
	assert d.exists('power by v') == true
	assert d.exists('my world') == false
}

fn bloom_filter_int_hash_func(value int) u32 {
	return u32(value) * 3 + 1
}

fn test_bloom_filter_int_hash_callback() {
	mut b := new_bloom_filter[int](bloom_filter_int_hash_func, 64, 1) or { panic(err) }
	assert !b.exists(7)
	b.add(7)
	assert b.exists(7)
	// With one hash, these inputs have distinct bit positions modulo 64.
	assert !b.exists(42)
	index := int((bloom_filter_int_hash_func(7) ^ salts[0]) % u32(64))
	assert b.table[index / 8] == u8(1 << (index % 8))

	b.add(42)
	assert b.exists(7)
	assert b.exists(42)
	assert !b.exists(13)
}

fn test_bloom_filter_fast_int_hash_callback() {
	mut b := new_bloom_filter_fast[int](bloom_filter_int_hash_func)
	assert !b.exists(7)
	b.add(7)
	b.add(42)
	b.add(7)
	assert b.exists(7)
	assert b.exists(42)
}

const bloom_membership_items = []string{len: 5_000, init: 'item-${index}'}

fn bloom_errors_hash(s string) u32 {
	return u32(hash.sum64_string(s, 0x12345678))
}

fn bloom_errors_other_hash(s string) u32 {
	return u32(hash.sum64_string(s, 0xdeadbeef))
}

fn bloom_errors_int_hash(v int) u32 {
	return u32(v) * 3 + 1
}

fn bit_count(table []u8) int {
	mut bits := 0
	for byte in table {
		mut mask := u8(1)
		for _ in 0 .. 8 {
			if byte & mask != 0 {
				bits++
			}
			mask <<= 1
		}
	}
	return bits
}

fn test_a_non_positive_table_size_is_rejected() ! {
	for size in [0, -8] {
		if _ := new_bloom_filter[string](bloom_errors_hash, size, 4) {
			return error('new_bloom_filter accepted table_size ${size}')
		} else {
			assert err.msg() == 'table_size should great that 0', 'table_size ${size}'
		}
	}
}

fn test_the_hash_count_must_stay_inside_the_supported_range() ! {
	for count in [0, 17] {
		if _ := new_bloom_filter[string](bloom_errors_hash, 64, count) {
			return error('new_bloom_filter accepted num_functions ${count}')
		} else {
			assert err.msg() == 'num_functions should between 1~16', 'num_functions ${count}'
		}
	}
	// the bounds themselves are accepted
	assert new_bloom_filter[string](bloom_errors_hash, 64, 1) != none
	assert new_bloom_filter[string](bloom_errors_hash, 64, 16) != none
}

fn test_union_requires_both_filters_to_be_configured_alike() ! {
	mut base := new_bloom_filter_fast[string](bloom_errors_hash)
	base.add('kept')
	altered_hash := new_bloom_filter_fast[string](bloom_errors_other_hash)
	other_size := new_bloom_filter[string](bloom_errors_hash, 1024, 4) or { panic(err) }
	other_count := new_bloom_filter[string](bloom_errors_hash, 16384, 8) or { panic(err) }
	for other in [altered_hash, other_size, other_count] {
		if _ := base.@union(other) {
			return error('@union accepted a differently configured filter')
		} else {
			assert err.msg() == 'Both filters must be created with the same values.'
		}
	}
	same := new_bloom_filter_fast[string](bloom_errors_hash)
	same.add('extra')
	merged := base.@union(same) or { panic(err) }
	assert merged.exists('kept')
	assert merged.exists('extra')
}

fn test_intersection_requires_both_filters_to_be_configured_alike() ! {
	mut base := new_bloom_filter_fast[string](bloom_errors_hash)
	base.add('kept')
	altered_hash := new_bloom_filter_fast[string](bloom_errors_other_hash)
	other_size := new_bloom_filter[string](bloom_errors_hash, 1024, 4) or { panic(err) }
	other_count := new_bloom_filter[string](bloom_errors_hash, 16384, 8) or { panic(err) }
	for other in [altered_hash, other_size, other_count] {
		if _ := base.intersection(other) {
			return error('intersection accepted a differently configured filter')
		} else {
			assert err.msg() == 'Both filters must be created with the same values.'
		}
	}
	same := new_bloom_filter_fast[string](bloom_errors_hash)
	same.add('kept')
	same.add('extra')
	shared := base.intersection(same) or { panic(err) }
	assert shared.exists('kept')
	assert !shared.exists('extra')
}

// The one thing a bloom filter must never do: claim an element it holds is
// absent. The documented trade-off only permits the other direction.
fn test_every_element_added_is_still_reported_present() {
	mut b := new_bloom_filter_fast[string](bloom_errors_hash)
	for item in bloom_membership_items {
		b.add(item)
	}
	for item in bloom_membership_items {
		assert b.exists(item), '${item} went missing'
	}
}

fn test_a_fresh_filter_reports_nothing_as_present() {
	b := new_bloom_filter_fast[string](bloom_errors_hash)
	for item in bloom_membership_items {
		assert !b.exists(item), 'an unpopulated filter reported ${item}'
	}
}

fn test_one_hash_function_sets_exactly_one_bit() {
	mut b := new_bloom_filter[int](bloom_errors_int_hash, 16384, 1) or { panic(err) }
	assert bit_count(b.table) == 0
	b.add(7)
	assert bit_count(b.table) == 1
	assert b.exists(7)
	b.add(7)
	assert bit_count(b.table) == 1
}

fn test_the_table_is_one_bit_per_requested_position() {
	mut b := new_bloom_filter[int](bloom_errors_int_hash, 13, 4) or { panic(err) }
	assert b.table.len == (13 + 7) / 8
	for i in 0 .. 50 {
		b.add(i)
	}
	assert b.table[1] & 0xe0 == 0, 'bits above position 13 were set'
	for i in 0 .. 50 {
		assert b.exists(i), 'added ${i} went missing'
	}
}

fn before(order []string, a string, b string) bool {
	return order.index(a) < order.index(b)
}

fn test_graph_diamond_order() {
	mut g := new_graph[string]()
	g.add_edge('compile', 'link')
	g.add_edge('compile', 'test')
	g.add_edge('link', 'package')
	g.add_edge('test', 'package')
	order := g.topo_sort()!
	assert order.len == 4
	assert order[0] == 'compile', 'sources first'
	assert order[3] == 'package', 'sinks last'
	assert before(order, 'compile', 'link')
	assert before(order, 'compile', 'test')
	assert before(order, 'link', 'package')
	assert before(order, 'test', 'package')
	assert !g.has_cycle()
	assert g.successors('compile').len == 2
	assert g.successors('package') == []
}

fn test_graph_cycle_errors() {
	mut g := new_graph[string]()
	g.add_edge('a', 'b')
	g.add_edge('b', 'c')
	g.add_edge('c', 'a')
	assert g.has_cycle()
	g.topo_sort() or {
		assert err.msg().contains('cycle'), 'error must name the problem'
		assert err.msg().contains('a') && err.msg().contains('b')
			&& err.msg().contains('c'), 'error must name the stuck nodes'
		return
	}
	assert false, 'cyclic graph must error'
}

fn test_graph_self_loop_and_isolated() {
	mut g := new_graph[string]()
	g.add_edge('x', 'x')
	assert g.has_cycle(), 'self-loop is a cycle'
	mut h := new_graph[string]()
	h.add_node('lonely')
	assert !h.has_cycle()
	assert h.topo_sort()! == ['lonely']
}

fn test_graph_int_keys_disconnected() {
	mut g := new_graph[int]()
	g.add_edge(1, 2)
	g.add_node(99)
	order := g.topo_sort()!
	assert order.len == 3
	assert before_int(order, 1, 2)
	assert order.contains(99)
}

fn before_int(order []int, a int, b int) bool {
	return order.index(a) < order.index(b)
}

fn test_successors_cannot_mutate_graph() {
	mut g := new_graph[string]()
	g.add_edge('a', 'b')
	mut next := g.successors('a')
	next[0] = 'unknown'
	next << 'another'
	assert g.successors('a') == ['b']
	assert g.topo_sort()! == ['a', 'b']
}

fn test_parallel_edges_and_empty_graph() {
	mut g := new_graph[int]()
	assert g.topo_sort()! == []
	g.add_edge(1, 2)
	g.add_edge(1, 2)
	assert g.topo_sort()! == [1, 2]
	assert !g.has_cycle()
}

fn test_exists() {
	mut set := Set[string]{}
	set.add('foo')
	assert set.exists('foo')
	assert set.exists('bar') == false
}

fn test_remove() {
	mut set := Set[string]{}
	set.remove('foo')
	set.add('foo')
	assert set.exists('foo')
	set.remove('foo')
	assert set.exists('foo') == false
}

fn test_size() {
	mut set := Set[string]{}
	set.add('foo')
	set.add('foo')
	assert set.size() == 1
}

fn test_pop() {
	mut set := Set[string]{}
	set.add('foo')
	set.pop() or { return }
	assert set.exists('foo') == false
}

fn test_clear() {
	mut set := Set[string]{}
	set.add('foo')
	set.clear()
	assert set.size() == 0
}

fn test_rest() {
	mut set := Set[string]{}
	set.add('foo')
	set.add('bar')
	array := set.rest() or { return }
	assert array.len == 1
}

fn test_equal() {
	mut first_set := Set[string]{}
	mut second_set := Set[string]{}
	first_set.add('foo')
	assert second_set != first_set
	second_set.add('foo')
	assert second_set == first_set
}

fn test_is_empty() {
	mut set := Set[string]{}
	assert set.is_empty()
	set.add('foo')
	assert set.is_empty() == false
}

fn test_union() {
	mut first_set := Set[string]{}
	mut second_set := Set[string]{}
	first_set.add_all(['b', 'c', 'd'])
	second_set.add_all(['a', 'e'])
	mut third_set := first_set.@union(second_set)
	assert first_set.elements.len == 3
	assert third_set.exists('a')
	assert third_set.exists('b')
	assert third_set.exists('c')
	assert third_set.exists('d')
	assert third_set.exists('e')
}

fn test_intersection() {
	mut first_set := Set[string]{}
	first_set.add_all(['foo', 'bar', 'baz'])
	mut second_set := Set[string]{}
	second_set.add_all(['bar', 'baz', 'boo'])
	mut third_set := first_set.intersection(second_set)
	assert first_set.exists('foo') == true
	assert third_set.exists('foo') == false
	assert third_set.exists('bar')
	assert third_set.exists('baz')
	assert third_set.exists('boo') == false
}

fn test_difference() {
	mut first_set := Set[string]{}
	mut second_set := Set[string]{}
	first_set.add_all(['foo', 'bar', 'baz'])
	second_set.add_all(['bar', 'baz', 'boo'])
	mut third_set := first_set - second_set
	assert third_set.exists('foo')
	assert third_set.exists('bar') == false
	assert third_set.exists('baz') == false
	assert third_set.exists('boo') == false
	first_set.clear()
	second_set.clear()
	third_set.clear()
	first_set.add_all(['bar', 'baz', 'boo'])
	second_set.add_all(['foo', 'bar', 'baz'])
	third_set = first_set - second_set
	assert third_set.exists('foo') == false
	assert third_set.exists('bar') == false
	assert third_set.exists('baz') == false
	assert third_set.exists('boo')
}

fn test_diff() {
	m := ['a', 'b', 'c']
	n := ['a', 'b', 'c']
	assert m == n
	mut set_m := Set[string]{}
	mut set_n := Set[string]{}
	set_m.add_all(m)
	set_n.add_all(n)
	assert set_m == set_n
	diff1 := set_m - set_n
	diff2 := set_n - set_m
	assert diff1 == diff2
}

fn test_subset() {
	mut set := Set[string]{}
	set.add_all(['a', 'b', 'c'])
	mut subset := Set[string]{}
	subset.add_all(['b', 'c'])
	assert set.subset(subset)
}

fn test_array() {
	mut set := Set[string]{}
	set.add_all(['a', 'b', 'c'])
	assert set.array().len == 3
}
