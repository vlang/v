import os

fn fastdfa_check_source(name string, source string, extra_flags []string) !string {
	root := os.join_path(os.vtmp_dir(), 'fastdfa_test_${os.getpid()}_${name}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, source)!
	mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-check']
	args << extra_flags
	args << source_file
	out := os.exec(args)
	assert out.exit_code == 0, '${name} failed to check: ${out.output}'
	return out.output.replace('\r\n', '\n')
}

const definite_none_source = 'fn main() {
	x := ?int(none)
	println(x?)
}
'

const definite_null_source = 'fn main() {
	p := &int(unsafe { nil })
	println(*p)
}
'

const conditional_source = 'fn conditional(cond bool) {
	mut x := ?int(none)
	if cond {
		x = 1
	}
	println(x?)
}
'

fn test_fastdfa_definite_none_deref() {
	out := fastdfa_check_source('none', definite_none_source, ['-fastdfa'])!
	assert out.contains('warning: fastdfa: definite none dereference of `x`'), out
}

fn test_fastdfa_definite_null_deref() {
	out := fastdfa_check_source('null', definite_null_source, ['-fastdfa'])!
	assert out.contains('warning: fastdfa: definite null dereference of `p`'), out
}

fn test_fastdfa_conditional_init_gives_up() {
	out := fastdfa_check_source('conditional', conditional_source, ['-fastdfa'])!
	assert !out.contains('fastdfa:'), out
}

fn test_fastdfa_initialized_on_all_paths() {
	source := 'fn all_paths(cond bool) {
	mut x := ?int(none)
	if cond {
		x = ?int(1)
	} else {
		x = ?int(2)
	}
	println(x?)
}
'
	out := fastdfa_check_source('all_paths', source, ['-fastdfa'])!
	assert !out.contains('fastdfa:'), out
}

fn test_fastdfa_unset_on_all_paths() {
	source := 'fn unset_all_paths(cond bool) {
	mut x := ?int(none)
	if cond {
		x = none
	} else {
		x = none
	}
	println(x?)
}
'
	out := fastdfa_check_source('unset_all_paths', source, ['-fastdfa'])!
	assert out.contains('warning: fastdfa: definite none dereference of `x`'), out
}

fn test_fastdfa_guarded_none() {
	source := 'fn guarded(cond bool) {
	mut x := ?int(none)
	if cond {
		x = 1
	}
	if x == none {
		return
	}
	println(x)
}
'
	out := fastdfa_check_source('guarded', source, ['-fastdfa'])!
	assert !out.contains('fastdfa:'), out
}

fn test_fastdfa_complex_flow_gives_up() {
	source := 'fn with_loop() {
	for i in 0 .. 3 {
		x := ?int(none)
		println(x?)
	}
}
fn with_closure() {
	f := fn () {
		x := ?int(none)
		println(x?)
	}
	f()
}
fn with_alias() {
	mut x := ?int(none)
	p := &x
	println(x?)
	_ = p
}
'
	out := fastdfa_check_source('complex', source, ['-fastdfa'])!
	assert !out.contains('fastdfa:'), out
}

fn test_fastdfa_default_build_has_no_new_diagnostics() {
	for name, source in {
		'none':        definite_none_source
		'null':        definite_null_source
		'conditional': conditional_source
	} {
		out := fastdfa_check_source('default_${name}', source, [])!
		assert !out.contains('fastdfa:'), '${name}: ${out}'
	}
}
