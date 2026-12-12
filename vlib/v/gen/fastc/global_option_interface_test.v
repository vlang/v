module fastc

import v.pref

// A concrete value assigned to a `__global` option of an interface type must be
// wrapped as that interface (boxed object plus type id) before it becomes the
// option payload, the same as for an option local; boxing the bare struct made
// interface dispatch on the unwrapped value panic (issue #32169).
fn test_fastc_global_option_interface_assignment_boxes_interface_payload() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	prefs.enable_globals = true
	generated := generate(r'module main
interface Clipboard {
	text() string
}
struct Fake {}
fn (f Fake) text() string {
	return "fake"
}
__global g_override = ?Clipboard(none)
fn current() string {
	if override := g_override {
		return override.text()
	}
	return "system"
}
fn main() {
	println(current())
	g_override = Fake{}
	println(current())
}
', 'global_option_interface.v', prefs) or { panic(err) }
	assignment := generated.split_into_lines().filter(it.trim_space().starts_with('g_override='))
	assert assignment.len == 1, generated
	assert assignment[0].contains('Clipboard __vf_bv = ((Clipboard){._object='), assignment[0]
	assert assignment[0].contains('._typ=__v_typeid_Fake}'), assignment[0]
	assert assignment[0].contains('sizeof(Clipboard)'), assignment[0]
}
