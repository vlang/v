import os

// A map or array literal argument whose values are builtin `.str()` conversions
// is a fresh temporary, as one whose values are concatenations is. When the
// callee only reads the parameter or stores a copy of it, the caller frees the
// literal after the call.
const autofree_str_conversion_literal_source = "struct Conn {
mut:
	params map[string]string
}

fn (mut c Conn) set_params(params map[string]string) {
	c.params = params
}

fn count(params map[string]string) int {
	return params.len
}

fn count_arr(params []string) int {
	return params.len
}

fn churn(n int) {
	mut keep := []string{}
	for i in 0 .. n {
		keep << 'zz' + i.str()
	}
}

fn main() {
	n := 12
	mut c := Conn{}
	eprintln('BEGIN map_str')
	assert count({'a': n.str()}) == 1
	eprintln('END map_str')
	eprintln('BEGIN map_plus')
	assert count({'a': '' + n.str()}) == 1
	eprintln('END map_plus')
	eprintln('BEGIN array_str')
	assert count_arr([n.str()]) == 1
	eprintln('END array_str')
	eprintln('BEGIN array_plus')
	assert count_arr(['' + n.str()]) == 1
	eprintln('END array_plus')
	// Both stores below replace a map of one entry.
	c.set_params({'w': '' + n.str()})
	eprintln('BEGIN store_str')
	c.set_params({'b': n.str()})
	eprintln('END store_str')
	eprintln('BEGIN store_plus')
	c.set_params({'b': '' + n.str()})
	eprintln('END store_plus')
	churn(10)
	assert c.params['b'] == '12'
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_frees_str_conversion_literal_args() {
	root := os.join_path(os.vtmp_dir(), 'autofree_str_conversion_literal_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_str_conversion_literal_source)!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', 'run', source])
	assert out.exit_code == 0, out.output
	for name in ['map', 'array', 'store'] {
		str_frees := region(out.output, '${name}_str').count('free ptr:')
		plus_frees := region(out.output, '${name}_plus').count('free ptr:')
		assert plus_frees > 0, '${name}: ${out.output}'
		assert str_frees == plus_frees, '${name}: ${out.output}'
	}
}
