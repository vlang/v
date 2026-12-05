module fastc

import v.pref

fn test_fastc_member_array_name_shadowing_a_reference_local() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	source := generate('module main
struct NodeStore { nodes []bool }
struct Store { a &NodeStore }
fn min_count(store &Store, mut nodes []bool) int {
	return if nodes.len < store.a.nodes.len { nodes.len } else { store.a.nodes.len }
}
fn main() {
	store := Store{a: &NodeStore{nodes: [true]}}
	mut nodes := [true, true]
	println(min_count(&store, mut nodes))
}
', 'member_reference.v', prefs) or { panic(err) }
	assert !source.contains('store->a->nodes->len'), source
	assert source.contains('store->a->nodes.len'), source
}
