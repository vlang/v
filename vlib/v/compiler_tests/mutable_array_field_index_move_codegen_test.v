// vtest ownership
import os
import v.cmdexec
import v.tempname

const owned_array_root = os.join_path(os.vtmp_dir(), 'v_owned_array_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(owned_array_root) or {}
}

// Build once on first use so either test can run independently.
fn owned_array_binary() !string {
	output := os.join_path(owned_array_root, 'array_cases') + $if windows { '.exe' } $else { '' }
	if os.is_file(output) {
		return output
	}
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	os.mkdir_all(owned_array_root)!
	source := os.join_path(owned_array_root, 'main.v')
	os.write_file(source, owned_array_source)!
	compile :=
		cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-nocache',
			'-no-parallel', '-o', output, source], '', {
			'VFLAGS':               ''
			'VTOOLS_CACHE_VERBOSE': ''
		})
	assert compile.exit_code == 0, compile.output
	assert compile.output.trim_space() == '', compile.output
	return output
}

fn check_owned_array_case(name string) ! {
	output := owned_array_binary()!
	run := os.exec([output, name])
	assert run.exit_code == 0, '${name}: ${run.output}'
	assert run.output.trim_space() == '${name} ok', run.output
}

// Under -ownership, reading an element through a `mut` receiver copies it: the
// array keeps owning its element, and the copy owns separate storage.
fn test_mutable_array_field_index_read_clones_source_slot() {
	check_owned_array_case('index')!
}

fn test_owned_array_mutations_keep_generated_drop_loops_well_formed() {
	check_owned_array_case('mutate')!
}

const owned_array_source = r"struct Item {
	path string
}

struct Queue {
mut:
	items []Item
	next int
}

fn (mut queue Queue) pop() Item {
	item := queue.items[queue.next]
	queue.next++
	return item
}

fn check_index() {
	mut queue := Queue{
		items: [Item{
			path: 'owned path'.to_owned()
		}]
	}
	item := queue.pop()
	assert item.path == 'owned path'
	assert queue.items[0].path == 'owned path'
	assert item.path.str != queue.items[0].path.str
	println('index ok')
}

fn check_mutate() {
	mut values := ['a', 'b', 'c']
	values.delete(1)
	assert values == ['a', 'c']
	values.clear()
	assert values.len == 0
	values = ['last']
	// The array has no outstanding aliases.
	unsafe { values.free() }
	assert values.len == 0
	mut nested := [['owned']]
	nested.pop()
	assert nested.len == 0
	println('mutate ok')
}

fn main() {
	match arguments()[1] {
		'index' { check_index() }
		'mutate' { check_mutate() }
		else { panic('unknown array fixture') }
	}
}
"
