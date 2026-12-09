module csv

struct Reader {
mut:
	data string
}

// new_reader creates a reader for the fixture's single comma-delimited row.
pub fn new_reader(data string) &Reader {
	return &Reader{
		data: data
	}
}

// read returns the fields from the fixture's row.
pub fn (mut r Reader) read() ![]string {
	if r.data == '' {
		return error('end of input')
	}
	fields := r.data.trim_right('\n').split(',')
	r.data = ''
	return fields
}
