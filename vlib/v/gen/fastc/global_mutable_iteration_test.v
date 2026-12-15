module fastc

import v.pref

fn test_fastc_global_iteration_keeps_immutable_local_shadow_rejection() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	prefs.enable_globals = true
	mut message := ''
	_ := generate(r'module main
__global values []int
fn main() {
	values := [1, 2]
	for mut value in values { value++ }
}
', 'immutable_global_shadow.v', prefs) or {
		message = err.msg()
		''
	}
	assert message.contains('mutable iteration over immutable collection'), message
}
