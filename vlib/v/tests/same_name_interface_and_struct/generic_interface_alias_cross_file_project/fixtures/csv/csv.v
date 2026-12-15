module csv

struct Reader {
mut:
	fields []string
}

// new_reader creates a reader over one row of pre-split fields.
pub fn new_reader(fields []string) &Reader {
	return &Reader{
		fields: fields
	}
}

// read returns the fields from the fixture's row.
pub fn (mut r Reader) read() ![]string {
	if r.fields.len == 0 {
		return error('end of input')
	}
	fields := r.fields
	r.fields = []
	return fields
}
