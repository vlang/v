const preset = {
	'HOME': 'root'
}

fn returned_preset() map[string]string {
	return preset
}

fn returned_local_map(preset map[string]string) map[string]string {
	return preset
}

fn test_returned_constant_map_has_its_own_entries() {
	mut values := returned_preset()
	for _, mut value in values {
		value = 'changed'
	}
	assert values['HOME'] == 'changed'
	assert preset['HOME'] == 'root'
	assert returned_preset()['HOME'] == 'root'
	assert returned_local_map({
		'HOME': 'local'
	})['HOME'] == 'local'
}

fn returned_preset_option() ?map[string]string {
	return preset
}

fn returned_preset_result() !map[string]string {
	return preset
}

fn test_option_and_result_return_independent_constant_maps() {
	mut optional := returned_preset_option() or { panic('missing preset') }
	optional['HOME'] = 'changed option'
	assert preset['HOME'] == 'root'
	mut result := returned_preset_result() or { panic(err) }
	result['HOME'] = 'changed result'
	assert preset['HOME'] == 'root'
	assert optional['HOME'] == 'changed option'
	assert result['HOME'] == 'changed result'
}

fn make_preset_reader(preset map[string]string) fn () map[string]string {
	return fn [preset] () map[string]string {
		return preset
	}
}

fn test_closure_capture_shadows_constant_map() {
	mut local := {
		'HOME': 'local'
	}
	read := make_preset_reader(local)
	mut returned := read()
	returned['HOME'] = 'updated'
	assert local['HOME'] == 'updated'
	assert preset['HOME'] == 'root'
}
