module crdt

fn test_dotted_version_vector_initial_state() {
	mut dvv := new_dotted_version_vector()
	assert dvv.len() == 0
	assert dvv.is_empty() == true
	assert dvv.actors().len == 0
	assert dvv.version('missing') == 0
	assert dvv.dot_count() == 0
	assert dvv.contains(new_dot('node_a', 1)) == false
	assert dvv == new_dotted_version_vector()
	assert !dvv.happens_before(&dvv)
	assert !dvv.happens_after(&dvv)
	assert !dvv.concurrent_with(&dvv)
}

fn test_dotted_version_vector_add_contiguous_and_ignored_dots() {
	mut dvv := new_dotted_version_vector()
	dvv.add(new_dot('node_a', 1))
	assert dvv.version('node_a') == 1
	assert dvv.contains(new_dot('node_a', 1)) == true
	assert dvv.contains(new_dot('node_a', 0)) == false
	assert dvv.contains(new_dot('node_a', 2)) == false
	assert dvv.dot_count() == 1
	assert dvv.len() == 1
	assert dvv.is_empty() == false

	dvv.add(new_dot('node_a', 2))
	assert dvv.version('node_a') == 2
	assert dvv.contains(new_dot('node_a', 2)) == true
	assert dvv.contains(new_dot('node_a', 3)) == false
	assert dvv.dot_count() == 2

	// Duplicate and zero-counter dots do not change the context.
	dvv.add(new_dot('node_a', 1))
	dvv.add(new_dot('node_a', 0))
	dvv.add(new_dot('node_b', 0))
	assert dvv.version('node_a') == 2
	assert dvv.contains(new_dot('node_b', 0)) == false
	assert dvv.len() == 1
	assert dvv.dot_count() == 2
}

fn test_dotted_version_vector_holes_and_compaction() {
	mut dvv := new_dotted_version_vector()
	dvv.add(new_dot('node_a', 3))
	assert dvv.version('node_a') == 0
	assert dvv.contains(new_dot('node_a', 1)) == false
	assert dvv.contains(new_dot('node_a', 2)) == false
	assert dvv.contains(new_dot('node_a', 3)) == true
	assert dvv.dot_count() == 1

	dvv.add(new_dot('node_a', 1))
	assert dvv.version('node_a') == 1
	assert dvv.contains(new_dot('node_a', 1)) == true
	assert dvv.contains(new_dot('node_a', 2)) == false
	assert dvv.contains(new_dot('node_a', 3)) == true
	assert dvv.dot_count() == 2

	// Filling the gap compacts all three dots into the version prefix.
	dvv.add(new_dot('node_a', 2))
	assert dvv.version('node_a') == 3
	assert dvv.contains(new_dot('node_a', 1)) == true
	assert dvv.contains(new_dot('node_a', 2)) == true
	assert dvv.contains(new_dot('node_a', 3)) == true
	assert dvv.contains(new_dot('node_a', 4)) == false
	assert dvv.dot_count() == 3
	assert dvv.len() == 1
}

fn test_dotted_version_vector_multiple_actors_and_counts() {
	mut dvv := new_dotted_version_vector()
	dvv.add(new_dot('node_b', 2))
	dvv.add(new_dot('node_b', 1))
	dvv.add(new_dot('node_a', 1))
	dvv.add(new_dot('node_a', 2))
	dvv.add(new_dot('node_a', 4))
	dvv.add(new_dot('node_c', 5))
	assert dvv.len() == 3
	assert dvv.actors() == ['node_a', 'node_b', 'node_c']
	assert dvv.version('node_a') == 2
	assert dvv.version('node_b') == 2
	assert dvv.version('node_c') == 0
	assert dvv.contains(new_dot('node_a', 4)) == true
	assert dvv.contains(new_dot('node_a', 3)) == false
	assert dvv.contains(new_dot('node_c', 5)) == true
	assert dvv.contains(new_dot('node_c', 4)) == false
	assert dvv.dot_count() == 2 + 2 + 2

	mut actors := dvv.actors()
	actors[0] = 'changed'
	assert dvv.actors() == ['node_a', 'node_b', 'node_c']
}

fn test_dotted_version_vector_from_dots_and_zero_actor() {
	dvv := from_dots([
		new_dot('node_a', 2),
		new_dot('node_a', 1),
		new_dot('node_a', 2),
		new_dot('', 1),
		new_dot('node_b', 0),
	])
	assert dvv.contains(new_dot('node_a', 1))
	assert dvv.contains(new_dot('node_a', 2))
	assert dvv.version('node_a') == 2
	assert dvv.contains(new_dot('', 1))
	assert dvv.len() == 2
	assert dvv.dot_count() == 3
	assert from_dots([]Dot{}).is_empty()
}

fn test_dotted_version_vector_merge_compacts_and_unions() {
	mut left := from_dots([new_dot('node_a', 1), new_dot('node_a', 3)])
	assert left.version('node_a') == 1
	assert left.contains(new_dot('node_a', 3))
	mut right := from_dots([new_dot('node_a', 2), new_dot('node_b', 2)])
	assert right.version('node_a') == 0
	assert right.contains(new_dot('node_a', 2))
	assert right.contains(new_dot('node_b', 2))

	mut merged := left
	merged.merge(&right)
	assert merged.version('node_a') == 3
	assert merged.contains(new_dot('node_a', 1))
	assert merged.contains(new_dot('node_a', 2))
	assert merged.contains(new_dot('node_a', 3))
	assert merged.contains(new_dot('node_a', 4)) == false
	assert merged.contains(new_dot('node_b', 2))
	assert merged.version('node_b') == 0
	assert merged.len() == 2
	assert merged.dot_count() == 4

	// Sources were not mutated.
	assert left.version('node_a') == 1
	assert left.contains(new_dot('node_a', 2)) == false
	assert right.version('node_a') == 0
	assert right.contains(new_dot('node_a', 1)) == false
	assert right.contains(new_dot('node_a', 2)) == true

	// Merging with oneself and with an empty vector is idempotent.
	mut self_merge := left
	self_merge.merge(&left)
	assert self_merge == left
	mut empty_merge := left
	empty := new_dotted_version_vector()
	empty_merge.merge(&empty)
	assert empty_merge == left
}

fn test_dotted_version_vector_merge_laws_and_gaps() {
	mut a := from_dots([new_dot('node_a', 1), new_dot('node_a', 4)])
	mut b := from_dots([new_dot('node_a', 2), new_dot('node_b', 2)])
	mut c := from_dots([new_dot('node_a', 3), new_dot('node_c', 1)])

	mut ab := a
	ab.merge(&b)
	mut ba := b
	ba.merge(&a)
	assert ab == ba

	mut left := a
	left.merge(&b)
	left.merge(&c)
	mut bc := b
	bc.merge(&c)
	mut right := a
	right.merge(&bc)
	assert left == right
	assert left.version('node_a') == 4
	assert left.contains(new_dot('node_b', 2))
	assert left.contains(new_dot('node_c', 1))
	assert left.dot_count() == 6
	assert left.len() == 3

	mut idempotent := left
	idempotent.merge(&c)
	idempotent.merge(&idempotent)
	assert idempotent == left

	// Non-contiguous union remains explicit above the compact prefix.
	mut gap_a := from_dots([new_dot('node_a', 1), new_dot('node_a', 4)])
	mut gap_b := from_dots([new_dot('node_a', 2)])
	gap_a.merge(&gap_b)
	assert gap_a.version('node_a') == 2
	assert gap_a.contains(new_dot('node_a', 3)) == false
	assert gap_a.contains(new_dot('node_a', 4)) == true
	assert gap_a.dot_count() == 3
}

fn test_dotted_version_vector_equality_and_causality() {
	empty := new_dotted_version_vector()
	a1 := from_dots([new_dot('node_a', 1)])
	a12 := from_dots([new_dot('node_a', 2), new_dot('node_a', 1)])
	a13 := from_dots([new_dot('node_a', 3), new_dot('node_a', 1)])
	a123 := from_dots([new_dot('node_a', 3), new_dot('node_a', 2), new_dot('node_a', 1)])
	b1 := from_dots([new_dot('node_b', 1)])

	assert a1 == from_dots([new_dot('node_a', 1)])
	assert a1 != a12
	assert a12 != a13
	assert empty.happens_before(&a1)
	assert a1.happens_after(&empty)
	assert a1.happens_before(&a12)
	assert a12.happens_after(&a1)
	assert a12.happens_before(&a123)
	assert a13.happens_before(&a123)
	assert a123.happens_after(&a13)
	assert !a12.happens_before(&a13)
	assert !a13.happens_before(&a12)
	assert a12.concurrent_with(&a13)
	assert a13.concurrent_with(&a12)
	assert a1.concurrent_with(&b1)
	assert !a1.happens_before(&b1)
	assert !b1.happens_before(&a1)
	assert !a1.concurrent_with(&a1)
	assert !a1.happens_before(&a1)
	assert !a1.happens_after(&a1)
}

fn test_dotted_version_vector_equality_rejects_different_explicit_dots() {
	assert from_dots([new_dot('node_a', 2)]) != from_dots([new_dot('node_b', 2)])
	assert from_dots([new_dot('node_a', 2)]) != from_dots([new_dot('node_a', 2), new_dot('node_a', 4)])
	assert from_dots([new_dot('node_a', 2), new_dot('node_a', 4)]) != from_dots([
		new_dot('node_a', 2),
		new_dot('node_a', 5),
	])
}

fn test_dotted_version_vector_max_counter() {
	mut dvv := new_dotted_version_vector()
	dvv.add(new_dot('node_a', max_u64))
	assert dvv.contains(new_dot('node_a', max_u64))
	assert dvv.version('node_a') == 0
	assert dvv.dot_count() == 1
	mut other := from_dots([new_dot('node_a', 1)])
	other.merge(&dvv)
	assert other.version('node_a') == 1
	assert other.contains(new_dot('node_a', max_u64))
	assert other.dot_count() == 2
}
