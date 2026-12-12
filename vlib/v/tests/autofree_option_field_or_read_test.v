// vtest vflags: -autofree -gc none
struct OptionalNames {
mut:
	names ?[]string
}

fn read_names(n int) ![]string {
	mut holder := OptionalNames{
		names: []string{cap: 4}
	}
	holder.names or { return error('none') } << 'a'.repeat(n)
	names := holder.names or { return error('none') }
	holder.names or { return error('none') } << 'b'.repeat(n)
	assert holder.names or { return error('none') } == ['aa', 'bb']
	return names
}

fn test_or_read_of_owned_option_field_is_independent() {
	names := read_names(2) or { panic(err) }
	assert names == ['aa']
}
