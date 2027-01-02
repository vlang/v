import os

// A method that returns a range of an array field of its receiver returns a
// clone, so the caller owns the result and frees it, like any other new array.
const autofree_return_field_slice_source = 'struct Page {
	data []u8
}

fn (p Page) key() []u8 {
	return p.data[1..3]
}

fn make_key() []u8 {
	return []u8{len: 2}
}

fn plain_len() int {
	k := make_key()
	return k.len
}

fn key_len(page Page) int {
	k := page.key()
	assert k == [u8(1), 2]
	return k.len
}

fn main() {
	page := Page{[]u8{len: 10, init: u8(index)}}
	eprintln("BEGIN plain")
	assert plain_len() == 2
	eprintln("END plain")
	eprintln("BEGIN slice")
	assert key_len(page) == 2
	eprintln("END slice")
	assert page.data.len == 10
	assert page.data[1] == 1
}
'

fn frees_in(output string, name string) int {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n').count('free ptr:')
}

fn run_traced(name string, src string) []string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, src) or { panic(err) }
	mut outputs := []string{}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_frees_slice_of_receiver_field() {
	for output in run_traced('autofree_return_field_slice', autofree_return_field_slice_source) {
		plain := frees_in(output, 'plain')
		assert plain > 0, output
		// The assert also frees the literal that it compares with the result.
		assert frees_in(output, 'slice') == plain + 1, output
	}
}
