import os
import v.cmdexec

const parallel_declaration_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_parallel_declaration_preserves_per_name_mutability() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_parallel_declaration_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// A later per-name modifier does not make subsequent targets mutable.
	source := $embed_file('testdata/parallel_immutable_assignment.vv').to_string()
	os.write_file(os.join_path(root, 'main.v'), source)!
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o',
		os.join_path(root, 'invalid'), root], '', parallel_declaration_compiler_env)
	assert build.exit_code != 0, 'FastC accepted an immutable assignment'
	assert build.output.contains('third') && build.output.contains('immutable'), build.output
}

fn test_fastc_if_expression_smartcast_subjects_are_evaluated_lazily() {
	$if !macos && !linux {
		return
	}
	vroot := os.real_path(os.join_path(@DIR, '../../../..'))
	root := os.join_path(os.vtmp_dir(), 'fastc_lazy_sum_subjects_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main
struct Record { count int }
type Item = Record | int
__global calls int
fn choose() int { calls++; return 0 }
fn guarded(items []Item, enabled bool) int {
	return if enabled && items.len > 0 && items[items.len - 1] is Record { items[items.len - 1].count } else { -1 }
}
fn main() {
	empty := []Item{}
	assert guarded(empty, true) == -1
	assert guarded(empty, false) == -1
	items := [Item(Record{count: 42})]
	assert guarded(items, true) == 42
	assert guarded(items, false) == -1
	variant := items[0]
	count := if true && variant is Record { variant.count } else { -1 }
	assert count == 42
	blocked := if false && items[choose()] is Record { 7 } else { -1 }
	assert blocked == -1
	assert calls == 0
	selected := if true && items[choose()] is Record { 7 } else { -1 }
	assert selected == 7
	assert calls == 1
	println("lazy sum subjects work")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none',
		'-enable-globals', '-o', program, root], vroot, {
		'VEXE':   @VEXE
		'VFLAGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'lazy sum subjects work', run.output
}
