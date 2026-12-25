import os

// With -autofree, a `@[manualfree]` function that reads a value from a map leaves the value in
// the map. The function gets its own copy, unless it only reads the value in code that cannot
// change a map.
const autofree_manualfree_map_read_source = "module main

struct State {
	n     int
mut:
	names []string
}

struct Conn {
mut:
	states map[string]State
	texts  map[string]string
	last   State
}

@[manualfree]
fn or_block(mut c Conn, key string) int {
	mut state := c.states[key] or { State{
		n: -1
	} }
	n := state.names.len
	unsafe {
		state.names.free()
	}
	return n
}

@[manualfree]
fn plain(c Conn, key string) int {
	state := c.states[key]
	return state.names.len
}

@[manualfree]
fn assigned(c Conn, key string) int {
	mut state := State{}
	state = c.states[key] or { State{} }
	return state.names.len
}

@[manualfree]
fn returned(c Conn, key string) State {
	return c.states[key] or { State{} }
}

@[manualfree]
fn branch(c Conn, key string) int {
	state := if key != '' { c.states[key] } else { State{} }
	return state.names.len
}

@[manualfree]
fn text(c Conn, key string) int {
	s := c.texts[key] or { '' }
	return s.len
}

@[manualfree]
fn kept(c Conn, key string) []string {
	state := c.states[key]
	return state.names
}

@[manualfree]
fn changed(c Conn, key string) int {
	mut state := c.states[key]
	state.names << 'z'
	return state.names.len
}

// The function reads the value after its map entry is replaced, deleted or freed.
@[manualfree]
fn replaced(mut c Conn, key string) int {
	old := c.states[key]
	c.states[key] = State{2, ['new'.repeat(9)]}
	return old.names[0].len
}

@[manualfree]
fn deleted(mut c Conn, key string) int {
	old := c.states[key]
	c.states.delete(key)
	return old.names[0].len
}

fn reset(mut c Conn, key string) {
	c.states[key] = State{}
}

fn (mut c Conn) reset_method(key string) {
	c.states[key] = State{}
}

@[manualfree]
fn replaced_in_call(mut c Conn, key string) int {
	old := c.states[key]
	reset(mut c, key)
	return old.names[0].len
}

@[manualfree]
fn replaced_in_method(mut c Conn, key string) int {
	old := c.states[key] or { return -1 }
	c.reset_method(key)
	return old.names[0].len
}

@[manualfree]
fn replaced_in_closure(mut c Conn, key string) int {
	old := c.states[key]
	mut p := unsafe { &c }
	change := fn [mut p, key] () {
		p.states[key] = State{}
	}
	change()
	return old.names[0].len
}

@[manualfree]
fn replaced_in_defer(mut c Conn, key string) int {
	old := c.states[key]
	defer {
		println(old.names[0].len)
	}
	c.states[key] = State{}
	return 0
}

@[manualfree]
fn replaced_in_loop(mut c Conn, key string) int {
	mut n := 0
	for i in 0 .. 2 {
		old := c.states[key]
		for j in 0 .. 2 {
			if old.names.len > 0 {
				n += old.names[0].len
			}
			if i == 0 && j == 0 {
				c.states[key] = State{3, ['in loop'.repeat(1)]}
			}
		}
	}
	return n
}

@[manualfree]
fn replaced_text(mut c Conn, key string) int {
	old := c.texts[key]
	c.texts[key] = 'new'.repeat(9)
	return old.len + int(old[0])
}

struct Outer {
mut:
	conn Conn
}

@[manualfree]
fn replaced_parent(mut o Outer, key string) int {
	old := o.conn.states[key]
	o.conn = Conn{}
	return old.names[0].len
}

@[manualfree]
fn through_alias(mut a Conn, b &Conn, key string) int {
	old := b.states[key]
	reset(mut a, key)
	return old.names[0].len
}

// The same for a map that is a local of the function.
@[manualfree]
fn local_replaced() int {
	mut m := map[string]State{}
	m['a'] = State{1, ['x'.repeat(4)]}
	old := m['a']
	m['a'] = State{2, ['y'.repeat(9)]}
	return old.names[0].len
}

@[manualfree]
fn local_stored_twice(mut c Conn) {
	mut m := map[string]State{}
	m['a'] = State{1, ['x'.repeat(4)]}
	c.states['p'] = m['a']
	c.states['q'] = m['a']
}

@[manualfree]
fn local_both_returned() (State, map[string]State) {
	mut m := map[string]State{}
	m['a'] = State{1, ['x'.repeat(4)]}
	s := m['a']
	return s, m
}

@[manualfree]
fn array_both_returned() (string, []string) {
	mut a := []string{}
	a << 'x'.repeat(4)
	s := a[0]
	return s, a
}

@[manualfree]
fn kept_in_field(mut c Conn, key string) {
	state := c.states[key]
	c.last = state
}

@[manualfree]
fn kept_name(c Conn, key string) string {
	state := c.states[key]
	return state.names[0]
}

@[manualfree]
fn kept_option(c Conn, key string) ?State {
	state := c.states[key]
	return state
}

@[manualfree]
fn kept_loop_name(c Conn, key string) string {
	state := c.states[key]
	for name in state.names {
		return name
	}
	return ''
}

@[manualfree]
fn read_only(c Conn, key string) int {
	mut n := 0
	state := c.states[key] or { return -1 }
	for i in 0 .. state.names.len {
		n += state.names[i].len
	}
	if state.names.len > 1 && state.names[1] == 'yy' {
		n++
	}
	return n
}

fn use_after_change() {
	for _ in 0 .. 2 {
		mut c := Conn{}
		fill := fn (mut c Conn) {
			c.states['a'] = State{1, ['x'.repeat(4), 'y'.repeat(4)]}
			c.texts['a'] = 'A'.repeat(4)
		}
		fill(mut c)
		assert replaced(mut c, 'a') == 4
		assert c.states['a'].names == ['new'.repeat(9)]
		fill(mut c)
		assert deleted(mut c, 'a') == 4
		assert c.states.len == 0
		fill(mut c)
		assert replaced_in_call(mut c, 'a') == 4
		fill(mut c)
		assert replaced_in_method(mut c, 'a') == 4
		fill(mut c)
		assert replaced_in_closure(mut c, 'a') == 4
		fill(mut c)
		assert replaced_in_defer(mut c, 'a') == 0
		fill(mut c)
		assert replaced_in_loop(mut c, 'a') == 22
		fill(mut c)
		assert replaced_text(mut c, 'a') == 69
		fill(mut c)
		assert through_alias(mut c, &c, 'a') == 4
		fill(mut c)
		kept_in_field(mut c, 'a')
		kept_in_field(mut c, 'a')
		assert c.last.names == c.states['a'].names
		for _ in 0 .. 2 {
			assert kept(c, 'a') == ['xxxx', 'yyyy']
			assert kept_name(c, 'a') == 'xxxx'
			option := kept_option(c, 'a') or { State{} }
			assert option.names == ['xxxx', 'yyyy']
			assert kept_loop_name(c, 'a') == 'xxxx'
		}
		mut o := Outer{}
		fill(mut o.conn)
		assert replaced_parent(mut o, 'a') == 4
		assert local_replaced() == 4
		local_stored_twice(mut c)
		assert c.states['p'].names == ['xxxx']
		assert c.states['q'].names == ['xxxx']
		c.states.delete('p')
		assert c.states['q'].names == ['xxxx']
		s, m := local_both_returned()
		assert s.names == ['xxxx']
		assert m['a'].names == ['xxxx']
		t, a := array_both_returned()
		assert t == 'xxxx'
		assert a == ['xxxx']
	}
}

fn main() {
	mut c := Conn{}
	c.states['a'] = State{1, ['x'.repeat(2), 'y'.repeat(2)]}
	c.texts['a'] = 'z'.repeat(3)
	for _ in 0 .. 2 {
		assert or_block(mut c, 'a') == 2
		assert plain(c, 'a') == 2
		assert assigned(c, 'a') == 2
		assert returned(c, 'a').names.len == 2
		assert branch(c, 'a') == 2
		assert text(c, 'a') == 3
		assert kept(c, 'a') == ['xx', 'yy']
		assert changed(c, 'a') == 3
	}
	eprintln('BEGIN read')
	for _ in 0 .. 2 {
		size := plain(c, 'a')
		assert size == 2
		total := read_only(c, 'a')
		assert total == 5
	}
	eprintln('END read')
	assert or_block(mut c, 'b') == 0
	assert c.states['a'].names == ['xx', 'yy']
	use_after_change()
	println('ok')
}
"

fn write_source(name string) (string, string) {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_manualfree_map_read_source) or { panic(err) }
	return root, source
}

// AddressSanitizer finds each read of a value that its map already freed.
fn test_autofree_manualfree_map_read_uses_no_freed_value() {
	$if windows {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root, source := write_source('autofree_manualfree_map_read_asan')
	defer { os.rmdir_all(root) or {} }
	// Some systems have clang without the sanitizer runtime.
	probe := os.join_path(root, 'probe.c')
	os.write_file(probe, 'int main(void) { return 0; }') or { panic(err) }
	if os.exec([clang, '-fsanitize=address', '-o', os.join_path(root, 'probe'), probe]).exit_code != 0 {
		return
	}
	old_options := os.getenv_opt('ASAN_OPTIONS')
	os.setenv('ASAN_OPTIONS', 'detect_leaks=0', true)
	defer {
		if options := old_options {
			os.setenv('ASAN_OPTIONS', options, true)
		} else {
			os.unsetenv('ASAN_OPTIONS')
		}
	}
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-cc', 'clang', '-cflags', '-fsanitize=address', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().ends_with('ok'), out.output
}

fn test_autofree_manualfree_map_read() {
	root, source := write_source('autofree_manualfree_map_read')
	defer { os.rmdir_all(root) or {} }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space().ends_with('ok'), '${jobs}: ${out.output}'
		// Only reading the value does not copy it.
		read := out.output.all_after('BEGIN read\n').all_before('END read\n')
		assert !read.contains('malloc'), '${jobs}: ${out.output}'
	}
}
