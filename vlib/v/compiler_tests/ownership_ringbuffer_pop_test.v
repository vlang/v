import os

const ownership_ringbuffer_pop_source = r"@[has_globals]
module main

import datatypes

__global drops = 0

struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {
	if r.id != 0 {
		unsafe { drops++ }
	}
}

fn main() {
	{
		mut rb := datatypes.new_ringbuffer[Resource](4)
		rb.push(Resource{id: 7})!
		got := rb.pop() or { panic(err) }
		assert got.id == 7
	}
	assert unsafe { drops } == 1
	println('ok')
}
"

// RingBuffer.pop must clear the popped slot so the returned owned Drop value is
// released by the caller only, not a second time by the buffer storage (#34608).
fn test_ownership_ringbuffer_pop_clears_the_popped_slot() {
	root := os.join_path(os.vtmp_dir(), 'ownership_ringbuffer_pop_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, ownership_ringbuffer_pop_source)!
	modes := [['-no-parallel'], []string{}]
	mut jobs := []thread os.Result{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		jobs << spawn os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
			'-gc', 'none', '-ownership', ...mode, '-o', output, 'run', source])
	}
	results := jobs.wait()
	for i, out in results {
		assert out.exit_code == 0, '${modes[i]}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${modes[i]}: ${out.output}'
	}
}

const autofree_ringbuffer_pop_source = "import datatypes

fn main() {
	mut rb := datatypes.new_ringbuffer[map[string]int](2)
	rb.push({'a': 1})!
	got := rb.pop()!
	println(got)
	assert got['a'] == 1
}
"

// Clearing the popped slot must not free the map that pop returns (-autofree).
fn test_autofree_ringbuffer_pop_keeps_the_returned_map() {
	root := os.join_path(os.vtmp_dir(), 'autofree_ringbuffer_pop_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_ringbuffer_pop_source)!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc', 'none',
		'-autofree', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == "{'a': 1}", out.output
}
