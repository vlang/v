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
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
			'none', '-ownership', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${mode}: ${out.output}'
	}
}
