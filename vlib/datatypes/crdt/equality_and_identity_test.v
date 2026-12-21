module crdt

fn test_counter_identity_accessors() {
	g := new_gcounter_with_id('node_a')
	assert g.id() == 'node_a'
	pn := new_pncounter_with_id('node_b')
	assert pn.id() == 'node_b'
}

fn test_gset_equality_rejects_different_elements() {
	mut a := new_gset[string]()
	mut b := new_gset[string]()
	a.add('x')
	assert (a == b) == false, 'different sizes are not equal'
	b.add('y')
	assert (a == b) == false, 'same size with different elements is not equal'
	mut c := new_gset[string]()
	c.add('x')
	assert a == c
}

fn test_vclock_equality_rejects_different_replicas() {
	mut a := new_vclock()
	mut b := new_vclock()
	a.set('node_a', 1)
	b.set('node_b', 1)
	assert (a == b) == false, 'equal counts on different replicas are not equal'
	assert (a == new_vclock()) == false, 'different sizes are not equal'
}

fn test_orset_equality_rejects_different_tags() {
	mut a := new_orset[string]()
	mut b := new_orset[string]()
	tag := a.add('x')
	assert (a == b) == false, 'different add-tag counts are not equal'
	b.add('y')
	assert (a == b) == false, 'same tag count with different elements is not equal'
	mut c := new_orset[string]()
	c.add('x')
	assert (a == c) == false, 'the same element with another tag is not equal'
	mut d := new_orset[string]()
	d.add_with_tag('x', tag)
	assert a == d, 'the same element with the same tag is equal'
	// A removal is part of the state even when both replicas share the add tags.
	a.remove('x')
	assert (a == d) == false, 'different remove-tag counts are not equal'

	// Same add tags and same removal-tag count, but different removed elements or tags.
	mut removed_x := new_orset[string]()
	mut removed_y := new_orset[string]()
	removed_x.add_with_tag('x', 'tag_x')
	removed_x.add_with_tag('y', 'tag_y')
	removed_y.add_with_tag('x', 'tag_x')
	removed_y.add_with_tag('y', 'tag_y')
	removed_x.remove('x')
	removed_y.remove('y')
	assert (removed_x == removed_y) == false, 'different removed elements are not equal'

	mut tag_a := new_orset[string]()
	mut tag_b := new_orset[string]()
	tag_a.add_with_tag('x', 'tag_1')
	tag_a.remove('x')
	tag_a.add_with_tag('x', 'tag_2')
	tag_b.add_with_tag('x', 'tag_2')
	tag_b.remove('x')
	tag_b.add_with_tag('x', 'tag_1')
	assert (tag_a == tag_b) == false, 'different removed tags are not equal'
}

fn test_ormap_equality_rejects_different_tags() {
	mut a := new_ormap[string, string]()
	a.set_with_tag('k', 'v', 'tag_a')
	mut b := new_ormap[string, string]()
	b.set_with_tag('j', 'v', 'tag_a')
	assert (a == b) == false, 'same tag count with different keys is not equal'
	mut c := new_ormap[string, string]()
	c.set_with_tag('k', 'v', 'tag_b')
	assert (a == c) == false, 'the same key with another tag is not equal'
	mut d := new_ormap[string, string]()
	d.set_with_tag('k', 'v', 'tag_a')
	assert a == d
	d.remove('k')
	assert (a == d) == false, 'different remove-tag counts are not equal'

	mut removed := new_ormap[string, string]()
	removed.set_with_tag('k', 'v', 'tag_a')
	mut live := new_ormap[string, string]()
	live.set_with_tag('k', 'v', 'tag_a')
	removed.remove('k')
	assert (removed == live) == false, 'removed tags are part of equality'

	mut swapped_a := new_ormap[string, string]()
	swapped_a.set_with_tag('k', 'v', 'tag_1')
	swapped_a.remove('k')
	swapped_a.set_with_tag('k', 'v', 'tag_2')
	mut swapped_b := new_ormap[string, string]()
	swapped_b.set_with_tag('k', 'v', 'tag_2')
	swapped_b.remove('k')
	swapped_b.set_with_tag('k', 'v', 'tag_1')
	assert (swapped_a == swapped_b) == false, 'different removed tags are not equal'
}

fn test_lwwmap_equality_rejects_different_keys() {
	mut a := new_lwwmap_with_id[string, int]('node_a')
	mut b := new_lwwmap_with_id[string, int]('node_a')
	a.set_with_timestamp('k1', 1, 10)
	b.set_with_timestamp('k2', 1, 10)
	assert (a == b) == false, 'same size but different keys'

	mut same_time_a := new_lwwmap_with_id[string, int]('node_a')
	mut same_time_b := new_lwwmap_with_id[string, int]('node_a')
	same_time_a.set_with_timestamp('k', 1, 10)
	same_time_b.set_with_timestamp('k', 2, 10)
	assert (same_time_a == same_time_b) == false, 'same timestamp and writer but different value'
}

fn test_mvregister_equality_rejects_different_values() {
	mut a := new_mvregister_with_id[string]('node_a')
	mut b := new_mvregister_with_id[string]('node_a')
	a.set('left')
	b.set('right')
	assert (a == b) == false, 'same writer and sequence but different value'
}

fn test_lwweset_equality_checks_bias_and_timestamps() {
	mut add_wins := new_lwweset_with_bias[string](.add_wins)
	mut remove_wins := new_lwweset_with_bias[string](.remove_wins)
	assert (add_wins == remove_wins) == false, 'the bias is part of equality'
	mut a := new_lwweset[string]()
	mut b := new_lwweset[string]()
	a.add_with_time('k', 10)
	b.add_with_time('k', 20)
	assert (a == b) == false, 'the add timestamp is part of equality'
	mut c := new_lwweset[string]()
	mut d := new_lwweset[string]()
	c.add_with_time('k', 10)
	d.add_with_time('k', 10)
	c.remove_with_time('k', 30)
	d.remove_with_time('k', 40)
	assert (c == d) == false, 'the remove timestamp is part of equality'
}
