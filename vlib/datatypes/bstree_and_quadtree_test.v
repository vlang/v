module datatypes

// Make an insert of one element and check if
// the bst is able to fin it.
fn test_insert_into_bst_one() {
	mut bst := BSTree[int]{}
	assert bst.insert(10) == true
	assert bst.contains(10) == true
	assert bst.contains(20) == false
}

// Make the insert of more element inside the BST
// and check if the BST is able to find all the values
fn test_insert_into_bst_two() {
	mut bst := BSTree[int]{}
	assert bst.insert(10)
	assert bst.insert(20)
	assert bst.insert(9)

	assert bst.contains(9)
	assert bst.contains(10)
	assert bst.contains(20)
	assert bst.contains(11) == false
}

// Test if the in_order_traversals list return the correct
// result array
fn test_in_order_bst_visit_one() {
	mut bst := BSTree[int]{}
	assert bst.insert(10)
	assert bst.insert(20)
	assert bst.insert(21)
	assert bst.insert(1)

	assert bst.in_order_traversal() == [1, 10, 20, 21]
}

// Test if the post_order_bst_visit return the correct
// result array
fn test_post_order_bst_visit_one() {
	mut bst := BSTree[int]{}
	assert bst.insert(10)
	assert bst.insert(20)
	assert bst.insert(21)
	assert bst.insert(1)

	assert bst.post_order_traversal() == [1, 21, 20, 10]
}

// Test if the pre_order_traversal return the correct result array
fn test_pre_order_bst_visit_one() {
	mut bst := BSTree[int]{}
	assert bst.insert(10)
	assert bst.insert(20)
	assert bst.insert(21)
	assert bst.insert(1)

	assert bst.pre_order_traversal() == [10, 1, 20, 21]
}

// After many insert check if we are abe to get the correct
// right and left value of the root.
fn test_get_left_root() {
	mut bst := BSTree[int]{}
	assert bst.insert(10)
	assert bst.insert(20)
	assert bst.insert(21)
	assert bst.insert(1)

	left_val := bst.to_left(10) or { -1 }
	assert left_val == 1

	right_val := bst.to_right(10) or { -1 }
	assert right_val == 20
}

// Check if BST panic if we call some operation on an empty BST.
fn test_get_left_on_empty_bst() {
	mut bst := BSTree[int]{}

	left_val := bst.to_left(10) or { -1 }
	assert left_val == -1

	right_val := bst.to_right(10) or { -1 }
	assert right_val == -1
}

// Check if accessing the left node of the leftmost non root node panics
fn test_to_left_on_leftmost_nonroot() {
	mut bst := BSTree[int]{}

	assert bst.insert(20)
	assert bst.insert(10)
	assert bst.insert(30)

	min := bst.min() or { -1 }
	assert min == 10
	left_val := bst.to_left(min) or { -1 }
	assert left_val == -1
}

// Check if accessing the right node of the rightmost non root node panics
fn test_to_right_on_rightmost_nonroot() {
	mut bst := BSTree[int]{}

	assert bst.insert(20)
	assert bst.insert(10)
	assert bst.insert(30)

	max := bst.max() or { -1 }
	assert max == 30
	right_val := bst.to_right(max) or { -1 }
	assert right_val == -1
}

// Check the remove operation if it is able to remove
// all elements required, and maintains the BST propriety.
fn test_remove_from_bst_one() {
	mut bst := BSTree[int]{}
	assert bst.insert(10)
	assert bst.insert(20)
	assert bst.insert(21)
	assert bst.insert(1)
	assert bst.in_order_traversal() == [1, 10, 20, 21]
	assert bst.remove(21)

	assert bst.in_order_traversal() == [1, 10, 20]
}

// Another test n the remove BST, this remove an intermediate node
// that it is a tricky operation.
fn test_remove_from_bst_two() {
	mut bst := BSTree[int]{}
	assert bst.insert(10)
	assert bst.insert(20)
	assert bst.insert(21)
	assert bst.insert(1)
	assert bst.in_order_traversal() == [1, 10, 20, 21]
	assert bst.remove(20)

	assert bst.in_order_traversal() == [1, 10, 21]
}

// check if we are able to get the max from the BST.
fn test_get_max_in_bst() {
	mut bst := BSTree[int]{}
	assert (bst.max() or { -1 }) == -1
	assert bst.insert(10)
	assert bst.insert(20)
	assert bst.insert(21)
	assert bst.insert(1)
	max := bst.max() or { -1 }
	assert max == 21
}

// check if we are able to get the min from the BST.
fn test_get_min_in_bst() {
	mut bst := BSTree[int]{}
	assert (bst.min() or { -1 }) == -1
	assert bst.insert(10)
	assert bst.insert(20)
	assert bst.insert(21)
	assert bst.insert(1)
	min := bst.min() or { -1 }
	assert min == 1
}

fn test_btree_string_basic() {
	mut m := new_btree[string, int]()
	assert m.is_empty()
	assert m.len() == 0
	m.set('pear', 3)
	m.set('apple', 1)
	m.set('plum', 4)
	assert m.len() == 3
	assert m.get('apple') or { -1 } == 1
	assert m.get('missing') or { -1 } == -1
	assert m.exists('plum')
	assert !m.exists('missing')
	m.set('apple', 10)
	assert m.len() == 3, 'replace must not grow the map'
	assert m.get('apple') or { -1 } == 10
	assert m.keys() == ['apple', 'pear', 'plum']
	assert m.delete('pear') == true
	assert m.delete('pear') == false
	assert m.keys() == ['apple', 'plum']
	assert (m.min_key() or { '' }) == 'apple'
	assert (m.max_key() or { '' }) == 'plum'
}

fn is_sorted(a []int) bool {
	for i in 1 .. a.len {
		if a[i - 1] >= a[i] {
			return false
		}
	}
	return true
}

fn test_btree_many_inserts_stay_sorted() {
	mut m := new_btree[int, int]()
	// deterministic pseudo-shuffle: 7919 is coprime to 1000
	for i in 0 .. 1000 {
		k := (i * 7919) % 1000
		m.set(k, k * 2)
	}
	assert m.len() == 1000
	keys := m.keys()
	assert keys.len == 1000
	assert is_sorted(keys)
	for k in 0 .. 1000 {
		assert m.get(k) or { -1 } == k * 2
	}
}

fn test_btree_delete_keeps_order() {
	mut m := new_btree[int, int]()
	for i in 0 .. 1000 {
		m.set((i * 7919) % 1000, i)
	}
	for k in 0 .. 1000 {
		if k % 2 == 0 {
			assert m.delete(k) == true
		}
	}
	assert m.len() == 500
	keys := m.keys()
	assert keys.len == 500
	assert is_sorted(keys)
	for k in keys {
		assert k % 2 == 1
	}
	assert m.delete(42) == false
	// delete everything, then reuse the tree (root shrink path)
	for k in keys {
		assert m.delete(k) == true
	}
	assert m.is_empty()
	assert (m.min_key() or { -1 }) == -1
	m.set(7, 7)
	assert m.get(7) or { -1 } == 7
}

fn test_btree_range_and_iterate() {
	mut m := new_btree[int, string]()
	for k in 0 .. 100 {
		m.set(k, 'v${k}')
	}
	assert m.range_keys(20, 29) == [20, 21, 22, 23, 24, 25, 26, 27, 28, 29]
	assert m.range_keys(0, 0) == [0]
	assert m.range_keys(99, 99) == [99]
	assert m.range_keys(50, 40) == []
	mut it := m.iterate(20, 22)
	mut got := []string{}
	for {
		e := it.next() or { break }
		got << '${e.key}=${e.value}'
	}
	assert got == ['20=v20', '21=v21', '22=v22']
}

fn test_btreeset_basic() {
	mut s := new_btree_set[string]()
	assert s.is_empty()
	assert s.add('b') == true
	assert s.add('a') == true
	assert s.add('c') == true
	assert s.add('a') == false, 'duplicate add must fail'
	assert s.len() == 3
	assert s.contains('b')
	assert !s.contains('z')
	assert (s.min() or { '' }) == 'a'
	assert (s.max() or { '' }) == 'c'
	assert s.range('a', 'b') == ['a', 'b']
	assert s.remove('b') == true
	assert s.remove('b') == false
	assert s.range('a', 'c') == ['a', 'c']
}

fn test_create() {
	mut qt := Quadtree{}
	test := qt.create(0, 0, 1340, 640, 8, 4, 0)
	test_clone := qt.create(0, 0, 1340, 640, 8, 4, 0)
	assert test == test_clone
}

fn test_insert() {
	mut qt := Quadtree{}
	mut test := qt.create(0, 0, 1340, 640, 8, 4, 0)
	mut pt := AABB{
		x:      100
		y:      50
		width:  60
		height: 100
	}
	assert test.particles == []
	test.insert(pt)
	assert test.particles[0] == pt
}

fn test_retrieve() {
	mut qt := Quadtree{}
	mut test := qt.create(0, 0, 1340, 640, 8, 4, 0)
	mut pt := AABB{
		x:      100
		y:      50
		width:  60
		height: 100
	}
	test.insert(pt)
	t := test.retrieve(pt)
	assert t[0] == pt
}

fn test_clear() {
	mut qt := Quadtree{}
	mut test := qt.create(0, 0, 1340, 640, 8, 4, 0)
	mut test_clone := qt.create(0, 0, 1340, 640, 8, 4, 0)
	mut pt := AABB{
		x:      100
		y:      50
		width:  60
		height: 100
	}
	test.split()
	test.insert(pt)
	assert test != test_clone
	test.clear()
	assert test == test_clone
}

fn test_get_nodes() {
	mut qt := Quadtree{}
	mut test := qt.create(0, 0, 1340, 640, 8, 4, 0)
	test.split()
	t := test.get_nodes()
	assert t.len == 4
}

fn test_split() {
	mut qt := Quadtree{}
	mut test := qt.create(0, 0, 1340, 640, 8, 4, 0)
	test.split()
	t := test.get_nodes()
	assert t.len == 4
}

fn test_get_index() {
	mut qt := Quadtree{}
	mut test := qt.create(0, 0, 1340, 640, 8, 4, 0)
	mut pt := AABB{
		x:      100
		y:      50
		width:  60
		height: 100
	}
	test.particles << pt
	t := test.get_index(pt)
	assert t == [1]
}

// A 9x9 grid spaced ten units apart never straddles a subdivision boundary of
// a 100x100 tree, so every point lands in exactly one quadrant and the stored
// count has to match the inserted count.
fn quadtree_grid() []AABB {
	mut points := []AABB{}
	for i in 0 .. 9 {
		for j in 0 .. 9 {
			points << AABB{
				x:      10.0 + f64(i * 10)
				y:      10.0 + f64(j * 10)
				width:  1
				height: 1
			}
		}
	}
	return points
}

fn quadtree_count_particles(q &Quadtree) int {
	mut total := q.particles.len
	for j in 0 .. q.nodes.len {
		total += quadtree_count_particles(&q.nodes[j])
	}
	return total
}

fn quadtree_level_sizes(q &Quadtree, mut sizes map[int]int) {
	if q.nodes.len > 0 {
		sizes[q.level + 1] = (sizes[q.level + 1] or { 0 }) + q.nodes.len
		for j in 0 .. q.nodes.len {
			quadtree_level_sizes(&q.nodes[j], mut sizes)
		}
	}
}

fn test_stays_flat_until_the_capacity_is_exceeded() {
	mut qt := Quadtree{}
	mut tree := qt.create(0, 0, 100, 100, 8, 4, 0)
	grid := quadtree_grid()
	for p in grid[..8] {
		tree.insert(p)
	}
	assert tree.particles.len == 8
	assert tree.nodes.len == 0
	assert quadtree_count_particles(&tree) == 8
	tree.insert(grid[8])
	assert tree.particles.len == 0
	assert tree.nodes.len == 4
	assert quadtree_count_particles(&tree) == 9
}

fn test_the_four_quadrants_tile_the_parent_perimeter() {
	mut qt := Quadtree{}
	mut tree := qt.create(0, 0, 100, 100, 1, 4, 0)
	tree.insert(quadtree_grid()[0])
	tree.insert(quadtree_grid()[80])
	assert tree.nodes.len == 4
	mut area := 0.0
	for node in tree.nodes {
		area += node.perimeter.width * node.perimeter.height
	}
	assert area == tree.perimeter.width * tree.perimeter.height
	// each quadrant is a quarter of the parent and shares one of its corners
	assert tree.nodes[0].perimeter.x == 50.0
	assert tree.nodes[0].perimeter.y == 0.0
	assert tree.nodes[1].perimeter.x == 0.0
	assert tree.nodes[1].perimeter.y == 0.0
	assert tree.nodes[2].perimeter.x == 0.0
	assert tree.nodes[2].perimeter.y == 50.0
	assert tree.nodes[3].perimeter.x == 50.0
	assert tree.nodes[3].perimeter.y == 50.0
	for node in tree.nodes {
		assert node.perimeter.width == 50.0
		assert node.perimeter.height == 50.0
		assert node.level == 1
		assert node.capacity == tree.capacity
		assert node.depth == tree.depth
	}
}

fn test_a_split_moves_every_particle_out_of_the_parent() {
	mut qt := Quadtree{}
	mut tree := qt.create(0, 0, 100, 100, 1, 5, 0)
	grid := quadtree_grid()
	for p in grid {
		tree.insert(p)
	}
	assert tree.particles.len == 0
	assert tree.nodes.len == 4
	assert quadtree_count_particles(&tree) == grid.len
}

fn test_the_stored_node_count_matches_a_level_by_level_count() {
	mut qt := Quadtree{}
	mut tree := qt.create(0, 0, 100, 100, 1, 5, 0)
	grid := quadtree_grid()
	for p in grid {
		tree.insert(p)
	}
	mut sizes := map[int]int{}
	quadtree_level_sizes(&tree, mut sizes)
	mut total := 0
	for _, n in sizes {
		total += n
	}
	assert total == tree.get_nodes().len
	assert sizes[1] == 4
	// no level may exceed the configured depth
	for level, _ in sizes {
		assert level <= tree.depth
	}
}

// NOTE: a particle that overlaps two subdivisions is stored once per quadrant
// it touches, so the tree can hold more particles than were inserted.
fn test_a_straddling_particle_is_stored_in_each_quadrant_it_touches() {
	mut qt := Quadtree{}
	mut tree := qt.create(0, 0, 100, 100, 0, 4, 0)
	// capacity 0 forces the split on the first insert
	tree.insert(AABB{
		x:      45
		y:      45
		width:  10
		height: 10
	})
	assert tree.nodes.len == 4
	assert tree.particles.len == 0
	assert quadtree_count_particles(&tree) == 4
}

// NOTE: a zero-sized particle sitting exactly on both midpoints matches no
// quadrant at all, so it is dropped rather than stored.
fn test_a_particle_exactly_on_a_midpoint_is_dropped() {
	mut qt := Quadtree{}
	mut tree := qt.create(0, 0, 100, 100, 0, 4, 0)
	tree.insert(AABB{
		x:      50
		y:      50
		width:  0
		height: 0
	})
	assert tree.nodes.len == 4
	assert tree.particles.len == 0
	assert quadtree_count_particles(&tree) == 0
}

// NOTE: nothing checks a particle against the perimeter, so a point far
// outside the root is filed under whichever quadrant its position selects.
fn test_a_particle_outside_the_perimeter_is_still_stored() {
	mut qt := Quadtree{}
	mut tree := qt.create(0, 0, 100, 100, 0, 4, 0)
	outside := AABB{
		x:      200
		y:      200
		width:  1
		height: 1
	}
	tree.insert(outside)
	assert quadtree_count_particles(&tree) == 1
}

fn test_a_depth_of_zero_never_subdivides() {
	mut qt := Quadtree{}
	mut tree := qt.create(0, 0, 100, 100, 1, 0, 0)
	grid := quadtree_grid()
	for p in grid {
		tree.insert(p)
	}
	assert tree.nodes.len == 0
	assert tree.particles.len == grid.len
	assert quadtree_count_particles(&tree) == grid.len
	assert tree.get_nodes().len == 0
}

fn test_retrieve_finds_every_point_that_was_inserted() {
	mut qt := Quadtree{}
	mut tree := qt.create(0, 0, 100, 100, 1, 5, 0)
	grid := quadtree_grid()
	for p in grid {
		tree.insert(p)
	}
	for p in grid {
		found := tree.retrieve(p)
		assert found.len > 0, 'retrieve returned nothing for ${p.x}, ${p.y}'
		mut has_p := false
		for g in found {
			if g == p {
				has_p = true
				break
			}
		}
		assert has_p, 'retrieve missed ${p.x}, ${p.y}'
	}
}

// retrieve is a region query: a wider box can return more particles, never
// fewer, and every particle the box actually overlaps has to be in the result.
fn test_retrieve_returns_a_superset_of_the_overlapping_points() {
	mut qt := Quadtree{}
	mut tree := qt.create(0, 0, 100, 100, 1, 5, 0)
	grid := quadtree_grid()
	for p in grid {
		tree.insert(p)
	}
	for i in 0 .. 5 {
		for j in 0 .. 5 {
			box := AABB{
				x:      f64(i * 18)
				y:      f64(j * 18)
				width:  20
				height: 20
			}
			mut overlapping := 0
			for p in grid {
				if p.x < box.x + box.width && p.x + p.width > box.x && p.y < box.y + box.height
					&& p.y + p.height > box.y {
					overlapping++
				}
			}
			found := tree.retrieve(box)
			assert found.len >= overlapping, 'box ${box.x}, ${box.y}: ${found.len} < ${overlapping}'
			for p in grid {
				if p.x >= box.x && p.x + p.width <= box.x + box.width && p.y >= box.y
					&& p.y + p.height <= box.y + box.height {
					mut has_p := false
					for g in found {
						if g == p {
							has_p = true
							break
						}
					}
					assert has_p, 'box ${box.x}, ${box.y} missed ${p.x}, ${p.y}'
				}
			}
		}
	}
}

fn test_clear_empties_every_generation() {
	mut qt := Quadtree{}
	mut tree := qt.create(0, 0, 100, 100, 1, 5, 0)
	grid := quadtree_grid()
	for p in grid {
		tree.insert(p)
	}
	assert tree.get_nodes().len > 4
	fresh := qt.create(0, 0, 100, 100, 1, 5, 0)
	tree.clear()
	assert tree == fresh
	assert tree.particles.len == 0
	assert tree.nodes.len == 0
	assert tree.get_nodes().len == 0
	assert quadtree_count_particles(&tree) == 0
}
