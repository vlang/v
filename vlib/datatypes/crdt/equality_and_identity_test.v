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
}

fn test_lwwmap_equality_rejects_different_keys() {
	mut a := new_lwwmap_with_id[string, int]('node_a')
	mut b := new_lwwmap_with_id[string, int]('node_a')
	a.set_with_timestamp('k1', 1, 10)
	b.set_with_timestamp('k2', 1, 10)
	assert (a == b) == false, 'same size but different keys'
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
