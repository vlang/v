// vtest ownership
import os
import v.cmdexec
import v.tempname

// Under -ownership, reading an element through a `mut` receiver copies it: the
// array keeps owning its element, and the copy owns separate storage.
fn test_mutable_array_field_index_read_clones_source_slot() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v_mutable_index_move_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v_mutable_index_move_input.v')
	output := os.join_path(root, 'v_mutable_index_move_program')
	os.write_file(source, "struct Item {
\tpath string
}

struct Queue {
mut:
\titems []Item
\tnext int
}

fn (mut queue Queue) pop() Item {
\titem := queue.items[queue.next]
\tqueue.next++
\treturn item
}

fn main() {
\tmut queue := Queue{
\t\titems: [Item{
\t\t\tpath: 'owned path'.to_owned()
\t\t}]
\t}
\titem := queue.pop()
\tassert item.path == 'owned path'
\tassert queue.items[0].path == 'owned path'
\tassert item.path.str != queue.items[0].path.str
\tprintln('ok')
}
") or {
		panic(err)
	}
	compile :=
		cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-nocache',
			'-no-parallel', '-o', output, source], '', {
			'VFLAGS':               ''
			'VTOOLS_CACHE_VERBOSE': ''
		})
	assert compile.exit_code == 0, compile.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_owned_array_mutations_keep_generated_drop_loops_well_formed() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v_owned_array_mutation_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v_owned_array_mutation_input.v')
	os.write_file(source,
		"fn main() {\n\tmut values := ['a', 'b', 'c']\n\tvalues.delete(1)\n\tassert values == ['a', 'c']\n\tvalues.clear()\n\tassert values.len == 0\n\tvalues = ['last']\n\t// The array has no outstanding aliases.\n\tunsafe { values.free() }\n\tassert values.len == 0\n\tmut nested := [['owned']]\n\tnested.pop()\n\tassert nested.len == 0\n\tprintln('ok')\n}\n")!
	out := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-no-parallel',
		'run', source], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == 'ok', out.output
}
