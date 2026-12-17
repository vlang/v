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

struct FlagPredicateCounter {
mut:
	calls int
}

fn (mut c FlagPredicateCounter) next() InterpolationMods {
	c.calls++
	return InterpolationMods.ctrl
}

fn test_flag_all_evaluates_mask_once() {
	mut c := FlagPredicateCounter{}
	assert InterpolationMods.ctrl.all(c.next())
	assert c.calls == 1
	assert !InterpolationMods.alt.all(c.next())
	assert c.calls == 2
}

fn check_flag_all_pointer_receiver(mods &InterpolationMods) {
	mut c := FlagPredicateCounter{}
	assert mods.all(c.next())
	assert c.calls == 1
}

fn test_flag_all_pointer_receiver_evaluates_mask_once() {
	mods := InterpolationMods.ctrl
	check_flag_all_pointer_receiver(&mods)
}
