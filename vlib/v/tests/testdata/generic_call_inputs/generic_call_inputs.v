module generic_call_inputs

// lookup returns the value for a fixture key.
pub fn lookup[T](key string, values map[string]T) !T {
	return values[key] or { return error('unknown fixture key') }
}

@[params]
pub struct ArrayKeyOptions {
pub:
	sorted bool
}

// empty_array_keys returns the keys whose string arrays are empty.
pub fn empty_array_keys[T](value T, options ArrayKeyOptions) []string {
	mut keys := []string{}
	$if T is map[string][]string {
		for key, items in value {
			if items.len == 0 {
				keys << key
			}
		}
	}
	if options.sorted {
		keys.sort()
	}
	return keys
}
