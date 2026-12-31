import os

// The value of `if v := m[key]` stays valid if the body replaces the map or array, or removes elements.
const autofree_guard_replaced_container_source = "struct Row {
	name string
	tags []string
}

struct Settings {
mut:
	values map[string]string
	list   []string
	rows   map[string]Row
	n      int
}

fn (mut s Settings) reset() {
	s.values = map[string]string{}
}

fn new(i int) Settings {
	return Settings{
		values: {
			'a': 'value \${i}'
		}
		list:   ['item \${i}', 'z \${i}']
		rows:   {
			'a': Row{'row \${i}', ['tag \${i}']}
		}
	}
}

fn field(i int) string {
	mut s := new(i)
	if v := s.values['a'] {
		s.values = map[string]string{}
		o := 'other \${i}'
		return '\${v}, \${o}'
	}
	return ''
}

fn whole(i int) string {
	mut s := new(i)
	if v := s.values['a'] {
		s = Settings{}
		o := 'other \${i}'
		return '\${v}, \${o}'
	}
	return ''
}

fn element(i int) string {
	mut s := new(i)
	if v := s.values['a'] {
		s.values['a'] = 'new \${i}'
		return '\${v}, \${s.values['a']}'
	}
	return ''
}

fn removed(i int) string {
	mut s := new(i)
	if v := s.values['a'] {
		s.values.delete('a')
		o := 'other \${i}'
		return '\${v}, \${o}'
	}
	return ''
}

fn in_array(i int) string {
	mut s := new(i)
	if v := s.list[0] {
		s.list = ['new \${i}']
		return '\${v}, \${s.list[0]}'
	}
	return ''
}

fn array_element(i int) string {
	mut s := new(i)
	if v := s.list[0] {
		s.list[0] = 'new \${i}'
		return '\${v}, \${s.list[0]}'
	}
	return ''
}

fn row(i int) string {
	mut s := new(i)
	if v := s.rows['a'] {
		s.rows = map[string]Row{}
		o := 'other \${i}'
		return '\${v.name} \${v.tags[0]}, \${o}'
	}
	return ''
}

fn local(i int) string {
	mut m := {
		'a': 'value \${i}'
	}
	if v := m['a'] {
		m = map[string]string{}
		o := 'other \${i}'
		return '\${v}, \${o}'
	}
	return ''
}

fn unrelated(i int) string {
	mut s := new(i)
	if v := s.values['a'] {
		s.n = 1
		return '\${v}, \${s.n}'
	}
	return ''
}

fn method(i int) string {
	mut s := new(i)
	if v := s.values['a'] {
		s.reset()
		o := 'other \${i}'
		return '\${v}, \${o}'
	}
	return ''
}

fn clear_all(mut s Settings) {
	s.values = map[string]string{}
}

fn argument(i int) string {
	mut s := new(i)
	if v := s.values['a'] {
		clear_all(mut s)
		o := 'other \${i}'
		return '\${v}, \${o}'
	}
	return ''
}

fn (mut s Settings) count() int {
	s.n++
	return s.n
}

fn number(i int) string {
	mut s := new(i)
	if v := s.rows['a'] {
		n := s.count()
		return '\${v.name}, \${n}'
	}
	return ''
}

fn use_field(n int) {
	text := field(n)
	assert text == 'value 3, other 3'
}

fn use_whole(n int) {
	text := whole(n)
	assert text == 'value 3, other 3'
}

fn use_element(n int) {
	text := element(n)
	assert text == 'value 3, new 3'
}

fn use_removed(n int) {
	text := removed(n)
	assert text == 'value 3, other 3'
}

fn use_in_array(n int) {
	text := in_array(n)
	assert text == 'item 3, new 3'
}

fn use_array_element(n int) {
	text := array_element(n)
	assert text == 'item 3, new 3'
}

fn use_row(n int) {
	text := row(n)
	assert text == 'row 3 tag 3, other 3'
}

fn use_local(n int) {
	text := local(n)
	assert text == 'value 3, other 3'
}

fn use_unrelated(n int) {
	text := unrelated(n)
	assert text == 'value 3, 1'
}

fn use_method(n int) {
	text := method(n)
	assert text == 'value 3, other 3'
}

fn use_argument(n int) {
	text := argument(n)
	assert text == 'value 3, other 3'
}

fn use_number(n int) {
	text := number(n)
	assert text == 'row 3, 1'
}

fn main() {
	use_field(3)
	use_whole(3)
	eprintln('BEGIN element')
	use_element(3)
	eprintln('END element')
	eprintln('BEGIN removed')
	use_removed(3)
	eprintln('END removed')
	eprintln('BEGIN in_array')
	use_in_array(3)
	eprintln('END in_array')
	eprintln('BEGIN array_element')
	use_array_element(3)
	eprintln('END array_element')
	use_row(3)
	use_local(3)
	eprintln('BEGIN unrelated')
	use_unrelated(3)
	eprintln('END unrelated')
	use_method(3)
	use_argument(3)
	eprintln('BEGIN number')
	use_number(3)
	eprintln('END number')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_guard_replaced_container() {
	root := os.join_path(os.vtmp_dir(), 'autofree_guard_replaced_container_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_guard_replaced_container_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['element', 'removed', 'in_array', 'array_element', 'unrelated', 'number'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
