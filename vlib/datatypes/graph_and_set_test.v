module datatypes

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
