import os

// With -autofree, storing a local in a container moves it there, but the local stays readable.
// So a second container (a map, a field, an element or a sum value) that stores the same local,
// directly or through an `if` or `match`, gets a copy. Without it both containers free the same
// string. The strings come from a method that makes them, and from methods that return the result
// of another method.
const autofree_moved_local_second_store_source = "module main

type Sum = int | string

struct Holder {
mut:
	s string
	t string
}

struct E {
	op string
}

fn (e E) inner() string {
	return '\${e.op}!'
}

fn (e E) key() string {
	return e.inner()
}

fn (e E) option_inner() ?string {
	return '\${e.op}!'
}

fn (e E) option_key() ?string {
	return e.option_inner()
}

fn string_append_map(e E) {
	mut arr := []string{}
	mut m := map[string]string{}
	for _ in 0 .. 3 {
		k := e.key()
		arr << k
		m[k] = k
	}
	println('string_append_map \${arr} \${m}')
}

fn string_append_map_lit(e E) {
	mut arr := []string{}
	mut m := map[string]string{}
	for _ in 0 .. 3 {
		k := e.key()
		arr << k
		m['x'] = k
	}
	println('string_append_map_lit \${arr} \${m}')
}

fn string_two_maps(e E) {
	mut m := map[string]string{}
	for _ in 0 .. 3 {
		k := e.key()
		m['x'] = k
		m['y'] = k
	}
	println('string_two_maps \${m}')
}

fn string_two_fields(e E) {
	mut m := map[string]string{}
	mut h := Holder{}
	for _ in 0 .. 3 {
		k := e.key()
		h.s = k
		h.t = k
		m['x'] = k
	}
	println('string_two_fields \${m} \${h.s} \${h.t}')
}

fn string_map_append(e E) {
	mut arr := []string{}
	mut m := map[string]string{}
	for _ in 0 .. 3 {
		k := e.key()
		m['x'] = k
		arr << k
		arr[0] = k
	}
	println('string_map_append \${arr} \${m}')
}

fn string_append_cond(e E) {
	mut arr := []string{}
	mut m := map[string]string{}
	for i in 0 .. 3 {
		k := e.key()
		arr << k
		m['x'] = if i > 0 { k } else { 'n' }
	}
	println('string_append_cond \${arr} \${m}')
}

fn string_append_match(e E) {
	mut arr := []string{}
	mut m := map[string]string{}
	for i in 0 .. 3 {
		k := e.key()
		arr << k
		m['x'] = match i {
			1 { k }
			else { 'n' }
		}
		m['y'] = k
	}
	println('string_append_match \${arr} \${m}')
}

fn string_append_sum(e E) {
	mut arr := []string{}
	mut sums := map[string]Sum{}
	for _ in 0 .. 3 {
		k := e.key()
		arr << k
		sums['x'] = Sum(k)
		sums['y'] = k
	}
	println('string_append_sum \${arr} \${sums}')
}

fn string_append_sums(e E) {
	mut arr := []string{}
	mut list := []Sum{}
	for i in 0 .. 3 {
		k := e.key()
		arr << k
		list << Sum(k)
		list << if i > 0 { Sum(k) } else { Sum('n') }
		list = [Sum(k)]
	}
	println('string_append_sums \${arr} \${list}')
}

fn option_append_map(e E) {
	mut arr := []string{}
	mut m := map[string]string{}
	for _ in 0 .. 3 {
		k := e.option_key() or { 'q' }
		arr << k
		m[k] = k
	}
	println('option_append_map \${arr} \${m}')
}

fn option_append_map_lit(e E) {
	mut arr := []string{}
	mut m := map[string]string{}
	for _ in 0 .. 3 {
		k := e.option_key() or { 'q' }
		arr << k
		m['x'] = k
	}
	println('option_append_map_lit \${arr} \${m}')
}

fn option_two_maps(e E) {
	mut m := map[string]string{}
	for _ in 0 .. 3 {
		k := e.option_key() or { 'q' }
		m['x'] = k
		m['y'] = k
	}
	println('option_two_maps \${m}')
}

fn option_two_fields(e E) {
	mut m := map[string]string{}
	mut h := Holder{}
	for _ in 0 .. 3 {
		k := e.option_key() or { 'q' }
		h.s = k
		h.t = k
		m['x'] = k
	}
	println('option_two_fields \${m} \${h.s} \${h.t}')
}

fn option_map_append(e E) {
	mut arr := []string{}
	mut m := map[string]string{}
	for _ in 0 .. 3 {
		k := e.option_key() or { 'q' }
		m['x'] = k
		arr << k
		arr[0] = k
	}
	println('option_map_append \${arr} \${m}')
}

fn option_append_cond(e E) {
	mut arr := []string{}
	mut m := map[string]string{}
	for i in 0 .. 3 {
		k := e.option_key() or { 'q' }
		arr << k
		m['x'] = if i > 0 { k } else { 'n' }
	}
	println('option_append_cond \${arr} \${m}')
}

fn option_append_match(e E) {
	mut arr := []string{}
	mut m := map[string]string{}
	for i in 0 .. 3 {
		k := e.option_key() or { 'q' }
		arr << k
		m['x'] = match i {
			1 { k }
			else { 'n' }
		}
		m['y'] = k
	}
	println('option_append_match \${arr} \${m}')
}

fn option_append_sum(e E) {
	mut arr := []string{}
	mut sums := map[string]Sum{}
	for _ in 0 .. 3 {
		k := e.option_key() or { 'q' }
		arr << k
		sums['x'] = Sum(k)
		sums['y'] = k
	}
	println('option_append_sum \${arr} \${sums}')
}

fn option_append_sums(e E) {
	mut arr := []string{}
	mut list := []Sum{}
	for i in 0 .. 3 {
		k := e.option_key() or { 'q' }
		arr << k
		list << Sum(k)
		list << if i > 0 { Sum(k) } else { Sum('n') }
		list = [Sum(k)]
	}
	println('option_append_sums \${arr} \${list}')
}

fn main() {
	e := E{'ab'.repeat(3)}
	eprintln('BEGIN string_append_map')
	string_append_map(e)
	eprintln('END string_append_map')
	eprintln('BEGIN string_append_map_lit')
	string_append_map_lit(e)
	eprintln('END string_append_map_lit')
	eprintln('BEGIN string_two_maps')
	string_two_maps(e)
	eprintln('END string_two_maps')
	eprintln('BEGIN string_two_fields')
	string_two_fields(e)
	eprintln('END string_two_fields')
	eprintln('BEGIN string_map_append')
	string_map_append(e)
	eprintln('END string_map_append')
	eprintln('BEGIN string_append_cond')
	string_append_cond(e)
	eprintln('END string_append_cond')
	eprintln('BEGIN string_append_match')
	string_append_match(e)
	eprintln('END string_append_match')
	eprintln('BEGIN string_append_sum')
	string_append_sum(e)
	eprintln('END string_append_sum')
	eprintln('BEGIN string_append_sums')
	string_append_sums(e)
	eprintln('END string_append_sums')
	eprintln('BEGIN option_append_map')
	option_append_map(e)
	eprintln('END option_append_map')
	eprintln('BEGIN option_append_map_lit')
	option_append_map_lit(e)
	eprintln('END option_append_map_lit')
	eprintln('BEGIN option_two_maps')
	option_two_maps(e)
	eprintln('END option_two_maps')
	eprintln('BEGIN option_two_fields')
	option_two_fields(e)
	eprintln('END option_two_fields')
	eprintln('BEGIN option_map_append')
	option_map_append(e)
	eprintln('END option_map_append')
	eprintln('BEGIN option_append_cond')
	option_append_cond(e)
	eprintln('END option_append_cond')
	eprintln('BEGIN option_append_match')
	option_append_match(e)
	eprintln('END option_append_match')
	eprintln('BEGIN option_append_sum')
	option_append_sum(e)
	eprintln('END option_append_sum')
	eprintln('BEGIN option_append_sums')
	option_append_sums(e)
	eprintln('END option_append_sums')
}
"

const autofree_moved_local_second_store_lines = {
	'append_map':     "['ababab!', 'ababab!', 'ababab!'] {'ababab!': 'ababab!'}"
	'append_map_lit': "['ababab!', 'ababab!', 'ababab!'] {'x': 'ababab!'}"
	'two_maps':       "{'x': 'ababab!', 'y': 'ababab!'}"
	'two_fields':     "{'x': 'ababab!'} ababab! ababab!"
	'map_append':     "['ababab!', 'ababab!', 'ababab!'] {'x': 'ababab!'}"
	'append_cond':    "['ababab!', 'ababab!', 'ababab!'] {'x': 'ababab!'}"
	'append_match':   "['ababab!', 'ababab!', 'ababab!'] {'x': 'n', 'y': 'ababab!'}"
	'append_sum':     "['ababab!', 'ababab!', 'ababab!'] {'x': Sum('ababab!'), 'y': Sum('ababab!')}"
	'append_sums':    "['ababab!', 'ababab!', 'ababab!'] [Sum('ababab!')]"
}

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_moved_local_second_store() {
	root := os.join_path(os.vtmp_dir(), 'autofree_moved_local_second_store_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	for jobs, callee in {
		'1': 'e.key()'
		'4': 'e.inner()'
	} {
		os.write_file(source, autofree_moved_local_second_store_source.replace('e.key()', callee)) or {
			panic(err)
		}
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		for name, line in autofree_moved_local_second_store_lines {
			for kind in ['string', 'option'] {
				label := '${kind}_${name}'
				assert out.output.contains('${label} ${line}\n'), '${jobs} ${label}: ${out.output}'
				r := region(out.output, label)
				allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
					|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
				assert allocs > 0, out.output
				// Printing a map or an array allocates strings that nothing frees.
				assert r.count('free ptr:') <= allocs, '${jobs} ${label}: ${r}'
			}
		}
	}
}
