import os

// The base64 helpers return a new string or byte array built over a fresh
// allocation, so a local that holds the result is freed: the callers free
// everything that they allocate. The test also runs with VJOBS=4. The array
// literal that the url helpers pass to `replace_each` comes from vcalloc, which
// only -d trace_vcalloc logs, so it is not counted here.
const autofree_base64_result_owned_source = "import encoding.base64

fn encode_bytes(b []u8) int {
	s := base64.encode(b)
	return s.len
}

fn encode_string(a string) int {
	s := base64.encode_str(a)
	return s.len
}

fn decode_bytes(a string) int {
	data := base64.decode(a)
	return data.len
}

fn decode_string(a string) int {
	s := base64.decode_str(a)
	return s.len
}

fn url_decode_bytes(a string) int {
	data := base64.url_decode(a)
	return data.len
}

fn url_decode_string(a string) int {
	s := base64.url_decode_str(a)
	return s.len
}

fn main() {
	b := 'abc'.bytes()
	p := 'x'.repeat(5)
	enc := 'eHh4eHg='.repeat(1)
	url := 'eHh4eHg'.repeat(1)
	mut n := 0
	eprintln('BEGIN encode')
	for _ in 0 .. 3 {
		n += encode_bytes(b)
	}
	eprintln('END encode')
	eprintln('BEGIN encode_str')
	for _ in 0 .. 3 {
		n += encode_string(p)
	}
	eprintln('END encode_str')
	eprintln('BEGIN decode')
	for _ in 0 .. 3 {
		n += decode_bytes(enc)
	}
	eprintln('END decode')
	eprintln('BEGIN decode_str')
	for _ in 0 .. 3 {
		n += decode_string(enc)
	}
	eprintln('END decode_str')
	eprintln('BEGIN url_decode')
	for _ in 0 .. 3 {
		n += url_decode_bytes(url)
	}
	eprintln('END url_decode')
	eprintln('BEGIN url_decode_str')
	for _ in 0 .. 3 {
		n += url_decode_string(url)
	}
	eprintln('END url_decode_str')
	assert b == 'abc'.bytes()
	assert p == 'xxxxx'
	assert n > 0
	println(n)
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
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
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_frees_base64_results() {
	for output in run_traced('autofree_base64_result_owned', autofree_base64_result_owned_source) {
		for name in ['encode', 'encode_str', 'decode', 'decode_str', 'url_decode', 'url_decode_str'] {
			r := region(output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, output
			assert r.count('free ptr:') == allocs, '${name}: ${output}'
		}
	}
}
