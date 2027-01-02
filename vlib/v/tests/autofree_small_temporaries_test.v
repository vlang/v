import os

// With -autofree, each of these forms makes a new string or struct that only one expression reads:
// a map key, the text that a slice copies, an operand, or the result that a loop takes a field of.
const autofree_small_temporaries_regions = ['map_key', 'map_key_text', 'map_key_or', 'slice_arg',
	'slice_len', 'slice_try', 'any', 'count', 'any_plus', 'any_interp', 'plus_arg', 'plus_both',
	'plus_or', 'interp_slices', 'plus_slices', 'loop_try', 'loop_call', 'loop_return',
	'plus_loop_variable', 'plus_slice_try']

const autofree_small_temporaries_source = "struct Pair {
	name string
	list []string
}

fn make_text(i int) string {
	return 'v\${i}'
}

fn try_text(i int) !string {
	if i > 90 {
		return error('big')
	}
	return 'v\${i}'
}

fn make_list(i int) []string {
	return [make_text(i), make_text(i + 1)]
}

fn make_pair(i int) Pair {
	return Pair{make_text(i), make_list(i)}
}

fn try_pair(i int) !Pair {
	if i > 90 {
		return error('big')
	}
	return make_pair(i)
}

fn length(s string) int {
	return s.len
}

fn use_map_key(i int) !int {
	m := {
		'v1': i
	}
	return m[make_text(i)]
}

fn use_map_key_text(i int) !int {
	m := {
		'v1': 'x\${i}'
	}
	return m[make_text(i)].len
}

fn use_map_key_or(i int) !int {
	m := {
		'v1': i
	}
	return m[make_text(i)] or { 7 }
}

fn use_slice_arg(i int) !int {
	return length(make_text(i)[0..1])
}

fn use_slice_len(i int) !int {
	return make_text(i)[1..].len
}

fn use_slice_try(i int) !int {
	x := try_text(i)![0..1]
	return x.len
}

fn use_any(i int) !int {
	return int(make_list(i).any(it == make_text(3)))
}

fn use_count(i int) !int {
	return make_list(i).count(it == make_text(3))
}

fn use_any_plus(i int) !int {
	return int(make_list(i).any(it + make_text(1) == 'v1v1'))
}

fn use_any_interp(i int) !int {
	return int(make_list(i).any('\${it}\${make_text(1)}' == 'v1v1'))
}

fn use_plus_arg(i int) !int {
	return length('0.' + try_text(i)!)
}

fn use_plus_both(i int) !int {
	x := make_text(i) + try_text(i)!
	return x.len
}

fn use_plus_or(i int) !int {
	x := '0.' + (try_text(i) or { 'none' })
	return x.len
}

fn use_interp_slices(i int) !int {
	s := 'abc\${i}def'
	x := '<\${s[1..2]}-\${s[2..]}>'
	return x.len
}

fn use_plus_slices(i int) !int {
	s := 'abc\${i}def'
	x := s[..2] + s[3..]
	return x.len + s.len
}

fn use_loop_try(i int) !int {
	mut n := 0
	for s in try_pair(i)!.list {
		n += s.len
	}
	return n
}

fn use_loop_call(i int) !int {
	mut n := 0
	for s in make_pair(i).list {
		n += s.len
	}
	return n
}

fn use_loop_return(i int) !int {
	for s in try_pair(i)!.list {
		if s.len > 1 {
			return s.len
		}
	}
	return 0
}

fn use_plus_loop_variable(i int) !int {
	mut n := 0
	for j in 0 .. 2 {
		x := 'a' + j.str().repeat(3)
		n += x.len + i
	}
	return n
}

fn use_plus_slice_try(i int) !int {
	s := 'q\${i}'
	x := s[..1] + try_text(i)!
	return x.len
}

fn main() {
	mut total := 0
	eprintln('BEGIN map_key')
	for i in 0 .. 4 {
		total += use_map_key(i)!
	}
	eprintln('END map_key')
	eprintln('BEGIN map_key_text')
	for i in 0 .. 4 {
		total += use_map_key_text(i)!
	}
	eprintln('END map_key_text')
	eprintln('BEGIN map_key_or')
	for i in 0 .. 4 {
		total += use_map_key_or(i)!
	}
	eprintln('END map_key_or')
	eprintln('BEGIN slice_arg')
	for i in 0 .. 4 {
		total += use_slice_arg(i)!
	}
	eprintln('END slice_arg')
	eprintln('BEGIN slice_len')
	for i in 0 .. 4 {
		total += use_slice_len(i)!
	}
	eprintln('END slice_len')
	eprintln('BEGIN slice_try')
	for i in 0 .. 4 {
		total += use_slice_try(i)!
	}
	eprintln('END slice_try')
	eprintln('BEGIN any')
	for i in 0 .. 4 {
		total += use_any(i)!
	}
	eprintln('END any')
	eprintln('BEGIN count')
	for i in 0 .. 4 {
		total += use_count(i)!
	}
	eprintln('END count')
	eprintln('BEGIN any_plus')
	for i in 0 .. 4 {
		total += use_any_plus(i)!
	}
	eprintln('END any_plus')
	eprintln('BEGIN any_interp')
	for i in 0 .. 4 {
		total += use_any_interp(i)!
	}
	eprintln('END any_interp')
	eprintln('BEGIN plus_arg')
	for i in 0 .. 4 {
		total += use_plus_arg(i)!
	}
	eprintln('END plus_arg')
	eprintln('BEGIN plus_both')
	for i in 0 .. 4 {
		total += use_plus_both(i)!
	}
	eprintln('END plus_both')
	eprintln('BEGIN plus_or')
	for i in 0 .. 4 {
		total += use_plus_or(i)!
	}
	eprintln('END plus_or')
	eprintln('BEGIN interp_slices')
	for i in 0 .. 4 {
		total += use_interp_slices(i)!
	}
	eprintln('END interp_slices')
	eprintln('BEGIN plus_slices')
	for i in 0 .. 4 {
		total += use_plus_slices(i)!
	}
	eprintln('END plus_slices')
	eprintln('BEGIN loop_try')
	for i in 0 .. 4 {
		total += use_loop_try(i)!
	}
	eprintln('END loop_try')
	eprintln('BEGIN loop_call')
	for i in 0 .. 4 {
		total += use_loop_call(i)!
	}
	eprintln('END loop_call')
	eprintln('BEGIN loop_return')
	for i in 0 .. 4 {
		total += use_loop_return(i)!
	}
	eprintln('END loop_return')
	eprintln('BEGIN plus_loop_variable')
	for i in 0 .. 4 {
		total += use_plus_loop_variable(i)!
	}
	eprintln('END plus_loop_variable')
	eprintln('BEGIN plus_slice_try')
	for i in 0 .. 4 {
		total += use_plus_slice_try(i)!
	}
	eprintln('END plus_slice_try')
	println('ok \${total}')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_small_temporaries() {
	root := os.join_path(os.vtmp_dir(), 'autofree_small_temporaries_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_small_temporaries_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok 277'), out.output
		for name in autofree_small_temporaries_regions {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
