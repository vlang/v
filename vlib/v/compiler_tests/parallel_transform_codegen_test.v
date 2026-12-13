import os
import v.cmdexec

fn test_generic_codegen_after_scoped_transform_with_two_workers() {
	root := os.join_path(os.vtmp_dir(), 'v3_scoped_smartcast_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	previous_jobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '2', true)
	defer {
		if value := previous_jobs {
			os.setenv('VJOBS', value, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	fixture := os.join_path(@VEXEROOT, 'vlib/v/checker/tests/generic_type_inference.vv')
	mut executable := os.join_path(root, 'generic_tree')
	$if windows {
		executable += '.exe'
	}
	// Two workers exercise the scoped specialization path. Constant generation
	// subsequently queries the checker after that arena has been released.
	compiled := cmdexec.run_with_timeout(@VEXE, ['-nocache', '-o', executable, fixture], 120_000)
	assert compiled.exit_code == 0, compiled.output
	ran := cmdexec.run_with_timeout(executable, [], 30_000)
	assert ran.exit_code == 0, ran.output
	assert ran.output.contains('alibaba'), ran.output
	assert ran.output.contains('12'), ran.output
}

const lmsr_vexe = @VEXE

// A worker of the parallel transform appends into a fixed share of the AST, sized
// by the cost of its functions. Lowering a function that is one dense `match`
// appends more than its node count, so two of them overflowed their regions:
// "array with the flag `.nogrow` cannot grow in size".
fn test_dense_matches_fit_their_transform_regions() {
	pid := os.getpid()
	src := os.join_path(os.temp_dir(), 'v3_large_match_shared_region_${pid}.v')
	out := os.join_path(os.temp_dir(), 'v3_large_match_shared_region_program_${pid}')
	defer {
		os.rm(src) or {}
		os.rm(out) or {}
		os.rm(out + '.c') or {}
	}
	branch_count := 5000
	mut leaves := []string{cap: branch_count}
	mut names := []string{cap: branch_count}
	mut calls := []string{cap: branch_count}
	for i in 0 .. branch_count {
		leaves << 'fn leaf_${i}() {}'
		names << "\t\t${i} { 'leaf_${i}' }"
		calls << '\t\t${i} { leaf_${i}() }'
	}
	source := 'module main

${leaves.join('\n')}

fn leaf_name(index int) string {
\treturn match index {
${names.join('\n')}
\t\telse { "" }
\t}
}

fn call_leaf(index int) {
\tmatch index {
${calls.join('\n')}
\t\telse {}
\t}
}

fn main() {
\tcall_leaf(4999)
\tassert leaf_name(4999) == "leaf_4999"
\tassert leaf_name(${branch_count}) == ""
}
'
	os.write_file(src, source) or { panic(err) }
	compile := os.exec([lmsr_vexe, '-nocache', '-no-memory-limit', '-b', 'c', '-o', out, src])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}
