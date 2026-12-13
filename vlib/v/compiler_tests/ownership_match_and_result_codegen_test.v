// vtest ownership
import os
import v.cmdexec
import v.tempname

// Match lowering produces an else-if chain. Post-transform type reannotation
// must walk very large generated tables without overflowing the native stack.
fn test_large_match_reannotation_does_not_overflow() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_large_match_reannotation_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v3_large_match_reannotation.v')
	out := os.join_path(root, 'v3_large_match_reannotation_program')
	mut branches := []string{cap: 1800}
	for i in 0 .. 1800 {
		branches << "\t\t'key_${i}' { return ${i} }"
	}
	source := 'module main

fn identity[T](value T) T {
\treturn value
}

fn classify(value string) int {
\tmatch value {
${branches.join('\n')}
\t\telse { return -1 }
\t}
}

fn main() {
\tassert classify(identity[string]("key_1799")) == 1799
}
'
	os.write_file(src, source) or { panic(err) }
	compile := cmdexec.run_in_merged_with_env(compiler, [src, '-d', 'ownership', '-b', 'c', '-o',
		out], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert compile.exit_code == 0, compile.output
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_generated_result_cleanup_roots_ierror_sentinels() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	env := {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	}
	root := os.join_path(os.vtmp_dir(), 'v3_ownership_sentinel_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v3_ownership_sentinel_input.v')
	os.write_file(source,
		"struct Node {\n\tvalue ?string\n\tchildren []Node\n}\n\nfn main() {\n\tnode := Node{\n\t\tvalue: 'kept'\n\t\tchildren: []Node{}\n\t}\n\tassert node.value or { '' } == 'kept'\n\tprintln('ok')\n}\n")!
	out :=
		cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-no-parallel',
			'-macos-v3-compat-c99', 'run', source], '', env)
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == 'ok', out.output

	os.write_file(source,
		"fn main() {\n\t\$if ownership ? {\n\t\tprintln('ownership')\n\t} \$else {\n\t\tprintln('standard')\n\t}\n}\n")!
	autofree := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-autofree', '-d', 'ownership',
		'-no-parallel', 'run', source], '', env)
	assert autofree.exit_code == 0, autofree.output
	assert autofree.output.trim_space() == 'ownership', autofree.output

	os.write_file(source,
		"fn make_value() !string {\n\terror('discarded')\n\treturn 'ok'\n}\n\nfn main() {\n\tprintln(make_value() or { panic(err) })\n}\n")!
	discarded_error :=
		cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-autofree', '-d', 'ownership',
			'-no-parallel', 'run', source], '', env)
	assert discarded_error.exit_code == 0, discarded_error.output
	assert discarded_error.output.trim_space() == 'ok', discarded_error.output
}

fn test_return_only_generic_specializations_emit_bodies() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_return_only_generic_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v3_return_only_generic_input.v')
	output := os.join_path(root, 'v3_return_only_generic_program')
	os.write_file(source, "fn make_default[T]() T {
	return T{}
}

fn err[T](message string) !T {
	return error(message)
}

fn parse_result_special[T](text string) !T {
	if text.len == 0 {
		return err[T]('empty')
	}
	return make_default[T]()
}

fn main() {
	flag := make_default[bool]()
	assert !flag
	value := parse_result_special[int]('') or { 7 }
	assert value == 7
	println('ok')
}
") or {
		panic(err)
	}
	compile := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-no-parallel',
		'-o', output, source], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert compile.exit_code == 0, compile.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}
