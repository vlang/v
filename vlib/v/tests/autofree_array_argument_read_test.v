import os

// These functions only read the array, so the caller frees a new array after the call.
const autofree_array_argument_read_source = "import os

struct Header {
	n int
}

fn (h Header) bytes() []u8 {
	return []u8{len: 16, init: u8(h.n + 65)}
}

struct Reader {
mut:
	pos  int
	data []u8
}

fn (mut r Reader) read(n int) []u8 {
	r.pos += n
	return r.data[r.pos - n..r.pos].clone()
}

fn save(path string, h Header) ! {
	mut f := os.create(path)!
	defer { f.close() }
	f.write(h.bytes()) or { return error('cannot write \${path}') }
}

// The length is only a number, also as an index of a pointer.
fn last(b []u8) u8 {
	mut buf := unsafe { malloc_noscan(b.len + 1) }
	unsafe {
		vmemcpy(buf, b.data, b.len)
		buf[b.len] = 0
	}
	c := unsafe { buf[b.len - 1] }
	unsafe { free(buf) }
	return c
}

fn note(mut sizes []int, n int) {
	sizes << n
}

fn note_size(mut sizes []int, b []u8) {
	note(mut sizes, b.len)
}

fn name(mut r Reader) string {
	return r.read(3).bytestr()
}

fn run(path string) int {
	mut r := Reader{
		data: [u8(65), 66, 67, 68, 69, 70]
	}
	assert name(mut r) == 'ABC'
	assert r.read(2).hex() == '4445'
	assert r.data[1..3].bytestr() == 'BC'
	assert r.data.bytestr() == 'ABCDEF'
	assert '<\${r.data.bytestr()}>' == '<ABCDEF>'
	assert '<' + r.data.bytestr() == '<ABCDEF'
	save(path, Header{1}) or { panic(err) }
	mut sizes := []int{}
	note_size(mut sizes, Header{2}.bytes())
	assert sizes.len == 1 && sizes[0] == 16
	return int(last(Header{3}.bytes())) + r.data.len
}

fn main() {
	path := os.args[1]
	run(path)
	eprintln('BEGIN')
	mut n := 0
	for _ in 0 .. 3 {
		n += run(path)
	}
	eprintln('END')
	assert n == 222
	assert os.read_file(path) or { panic(err) } == 'BBBBBBBBBBBBBBBB'
	println('ok')
}
"

fn test_autofree_frees_array_argument_read() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_argument_read_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_argument_read_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source, os.join_path(root, 'out.txt')])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}
