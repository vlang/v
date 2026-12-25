import os

// A map or array argument is freed after the call when the callee only reads
// its keys and elements in `for k, v in p`. Each loop frees all it allocates,
// as a callee that only reads `p.len` does. A callee that keeps the values
// leaves the argument alone.
const autofree_param_for_in_read_source = "fn map_len(m map[string]string) int {
	return m.len
}

// map_read only reads the keys and values of m in its loop.
fn map_read(m map[string]string) int {
	mut n := 0
	for k, v in m {
		n += k.len + v.len
	}
	return n
}

fn words_len(words []string) int {
	return words.len
}

// words_read only reads the elements of words in its loop.
fn words_read(words []string) int {
	mut n := 0
	for i, word in words {
		n += i + word.len
	}
	return n
}

// keep stores a copy of each value of m, so its argument is freed and kept stays valid.
fn keep(mut kept []string, m map[string]string) {
	for _, v in m {
		kept << v
	}
}

fn main() {
	p := 'w'
	mut n := 0
	eprintln('BEGIN map_len')
	for i in 0 .. 3 {
		n += map_len({
			'a\${i}': '\${p}\${i}'
			'b\${i}': '\${p}\${p}'
		})
	}
	eprintln('END map_len')
	eprintln('BEGIN map_read')
	for i in 0 .. 3 {
		n += map_read({
			'a\${i}': '\${p}\${i}'
			'b\${i}': '\${p}\${p}'
		})
	}
	eprintln('END map_read')
	eprintln('BEGIN words_len')
	for i in 0 .. 3 {
		n += words_len(['\${p}\${i}', '\${p}\${p}'])
	}
	eprintln('END words_len')
	eprintln('BEGIN words_read')
	for i in 0 .. 3 {
		n += words_read(['\${p}\${i}', '\${p}\${p}'])
	}
	eprintln('END words_read')
	mut kept := []string{}
	eprintln('BEGIN keep')
	keep(mut kept, {
		'a': '\${p}3'
	})
	eprintln('END keep')
	assert kept == ['w3']
	assert n == 3 * 2 + 3 * 8 + 3 * 2 + 3 * 5
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

// unfreed is the allocations of a region minus its frees. Some allocations
// (such as those of a map) are not traced, so compare it between regions.
fn unfreed(output string, name string) int {
	r := region(output, name)
	allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan')).len
	return allocs - r.count('free ptr:')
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

fn test_autofree_frees_argument_read_in_for_in() {
	for output in run_traced('autofree_param_for_in_read', autofree_param_for_in_read_source) {
		assert region(output, 'map_len').count('free ptr:') > 0, output
		assert unfreed(output, 'map_read') == unfreed(output, 'map_len'), output
		assert region(output, 'words_len').count('free ptr:') > 0, output
		assert unfreed(output, 'words_read') == unfreed(output, 'words_len'), output
		assert region(output, 'keep').count('free ptr:') > 0, output
	}
}
