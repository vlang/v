module pref

fn test_eval_feature_condition() {
	mut p := new_preferences()
	p.featdefs['WAYLAND'] = ''
	p.featdef_values['WAYLAND'] = false
	p.featdefs['X11'] = ''
	p.featdef_values['X11'] = true
	assert eval_feature_condition(p, 'WAYLAND || X11')
	assert !eval_feature_condition(p, 'WAYLAND && X11')
	assert !eval_feature_condition(p, '!(WAYLAND || X11)')
	assert eval_feature_condition(p, '(WAYLAND || X11) && !WAYLAND')
	assert !eval_feature_condition(p, 'true && false')
	assert eval_feature_condition(p, 'true')
	assert !eval_feature_condition(p, 'false')
	p.featdefs['GFX'] = 'WAYLAND || X11'
	p.featdef_values['GFX'] = eval_feature_condition(p, p.featdefs['GFX'])
	assert p.comptime_feature_value('GFX')
	assert !p.comptime_feature_value('WAYLAND')
	assert comptime_flag_value(p, 'GFX')
}

fn test_target_comptime_sizes() {
	p := new_preferences()
	assert p.target.comptime_pointer_size() == p.target.pointer_bits
	assert p.target.comptime_pointer_size() in [32, 64]
	assert p.target.comptime_vector_size() in [0, 128]
}
