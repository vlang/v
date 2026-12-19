import os

// A string argument of a `!` call is freed after the call when the callee only
// reads it with `bytes()`, which copies it, and keeps a clone. It frees as much
// as a callee that makes its own byte array.
const autofree_param_string_bytes_source = "struct Catalog {
mut:
	texts []string
	sizes []int
}

// add_len makes its own byte array instead of copying text.
fn (mut c Catalog) add_len(text string) ! {
	source := []u8{len: text.len}
	if source.len == 0 {
		return error('empty')
	}
	c.sizes << source.len
	c.texts << text.clone()
}

// add reads text with bytes(), which copies it, and keeps only a clone.
fn (mut c Catalog) add_bytes(text string) ! {
	source := text.bytes()
	if source.len == 0 {
		return error('empty')
	}
	c.sizes << source.len
	c.texts << text.clone()
}

fn main() {
	mut c := Catalog{
		texts: []string{cap: 20}
		sizes: []int{cap: 20}
	}
	id := 'INT'
	eprintln('BEGIN len')
	for i in 0 .. 3 {
		c.add_len('T\${i} \${id}') or { panic(err) }
	}
	eprintln('END len')
	eprintln('BEGIN bytes')
	for i in 0 .. 3 {
		c.add_bytes('T\${i} \${id}') or { panic(err) }
	}
	eprintln('END bytes')
	assert c.texts.len == 6
	assert c.texts[5] == 'T2 INT'
	assert c.sizes[5] == 6
}
"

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

fn test_autofree_frees_string_argument_read_by_bytes() {
	for output in run_traced('autofree_param_string_bytes', autofree_param_string_bytes_source) {
		len := frees_in(output, 'len')
		assert len > 0, output
		assert frees_in(output, 'bytes') == len, output
	}
}
