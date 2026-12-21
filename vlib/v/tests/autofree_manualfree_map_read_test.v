import os

// With -autofree, a `@[manualfree]` function that reads a value from a map leaves the value in
// the map. The function gets its own copy only if it frees, changes or keeps the value.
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
	}
	eprintln('END read')
	assert or_block(mut c, 'b') == 0
	assert c.states['a'].names == ['xx', 'yy']
	println('ok')
}
"

fn test_autofree_manualfree_map_read() {
	root := os.join_path(os.vtmp_dir(), 'autofree_manualfree_map_read_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_manualfree_map_read_source) or { panic(err) }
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
