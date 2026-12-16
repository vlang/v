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
