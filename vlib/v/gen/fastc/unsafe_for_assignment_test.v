module fastc

import v.pref

fn test_fastc_for_assignment_outside_unsafe_rejects_immutable_binding() {
	$if !macos && !linux {
		return
	}
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	generate('module main\nfn main() { current := 0; for current = 0; current < 2; current++ {} }',
		'immutable_for_assignment.v', prefs) or {
		assert err.msg().contains('assignment to immutable loop variable `current`'), err.msg()
		return
	}
	assert false, 'immutable loop assignment outside unsafe must remain rejected'
}
