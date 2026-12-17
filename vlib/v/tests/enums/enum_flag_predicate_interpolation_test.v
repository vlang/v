@[flag]
enum InterpolationMods {
	ctrl
	alt
}

fn check_mut_flags(mut mods InterpolationMods) {
	assert '${mods.has(.ctrl)}' == 'true'
	assert '${mods.all(.ctrl | .alt)}' == 'false'
	assert '${mods.is_empty()}' == 'false'
	mods.clear_all()
	assert '${mods.has(.ctrl)}' == 'false'
	assert '${mods.all(.ctrl)}' == 'false'
	assert '${mods.is_empty()}' == 'true'
}

fn test_flag_predicate_interpolation() {
	mut mods := InterpolationMods.ctrl
	assert '${mods.has(.ctrl)}' == 'true'
	assert '${mods.all(.ctrl | .alt)}' == 'false'
	assert '${mods.is_empty()}' == 'false'
	assert 'empty: ${mods.is_empty():5}' == 'empty: false'
	check_mut_flags(mut mods)
	assert '${mods.is_empty()}' == 'true'
}
