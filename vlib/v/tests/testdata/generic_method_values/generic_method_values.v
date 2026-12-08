module generic_method_values

@[params]
pub struct TextOptions {
pub:
	quote bool
}

// field_text returns the fixture's string field, with quotes when requested.
pub fn field_text[T](value T, options TextOptions) string {
	text := value.s1
	if options.quote {
		return '"${text}"'
	}
	return text
}

// default_value returns the default T for the empty fixture.
pub fn default_value[T](source string) !T {
	expected := $if T.unaliased_typ is $array { '[]' } $else { '{}' }
	if source != expected {
		return error('expected an empty fixture')
	}
	return T{}
}

// file_entries returns the fixture's keys and file names for a map or map alias.
pub fn file_entries[T](value T) []string {
	$if T.unaliased_typ is $map {
		return files_from_map(value)
	}
	return []string{}
}

fn files_from_map[T](value map[string]T) []string {
	mut entries := []string{cap: value.len}
	for key, entry in value {
		entries << '${key}:${entry.file}'
	}
	return entries
}
