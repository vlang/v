import os

// Every `#flag -D...` of a V program also reaches the C build of the bundled
// libgc. Programs use these macros to trim `windows.h` (for example raylib
// bindings, whose names clash with the Win32 API), so `gc.c` must compile with them.
const windows_header_macro_sets = [['-DNOUSER'], ['-DNOMSG'], ['-DNOUSER', '-DNOGDI']]

fn windows_target_gcc() ?string {
	name := $if windows { 'gcc' } $else { 'x86_64-w64-mingw32-gcc' }
	return os.find_abs_path_of_executable(name) or { return none }
}

fn test_bundled_libgc_compiles_with_windows_header_exclusion_macros() {
	gcc := windows_target_gcc() or { return }
	libgc_dir := os.join_path(@VEXEROOT, 'thirdparty', 'libgc')
	gc_source := os.join_path(libgc_dir, 'gc.c')
	if !os.is_file(gc_source) {
		return
	}
	include_dir := os.join_path(libgc_dir, 'include')
	// The defines that builtin_d_gcboehm.c.v passes for a Windows build with gcc.
	gc_defines := '-DGC_THREADS=1 -DTHREAD_LOCAL_ALLOC=1 -DGC_NOT_DLL=1 -DGC_WIN32_THREADS=1 -DUNICODE=1 -D_UNICODE=1 -DNO_MSGBOX_ON_ERROR=1 -DCONSOLE_LOG=1 -DGC_BUILTIN_ATOMIC=1 -DALL_INTERIOR_POINTERS=1 -DNO_WRAP_MARK_SOME=1'
	for macros in windows_header_macro_sets {
		cmd := '${os.quoted_path(gcc)} -fsyntax-only -w ${gc_defines} -I ${os.quoted_path(include_dir)} ${macros.join(' ')} ${os.quoted_path(gc_source)}'
		res := os.exec([gcc, '-fsyntax-only', '-w', ...(os.split_args(gc_defines) or { panic(err) }),
			'-I', include_dir, ...macros, gc_source])
		assert res.exit_code == 0, '${cmd}\n${res.output}'
	}
}

const a = [4, 5, 1, 2, 5, 9]

fn test_map() {
	assert a.map(it) == a
	assert a.map(it * 10) == [40, 50, 10, 20, 50, 90]

	assert a.map(|x| x) == a
	assert a.map(|x| x * 10) == [40, 50, 10, 20, 50, 90]
	assert a.map(|x| 'x: ${x}') == ['x: 4', 'x: 5', 'x: 1', 'x: 2', 'x: 5', 'x: 9']
	assert a.map(|x| f64(x) * 10.0) == [40.0, 50.0, 10.0, 20.0, 50.0, 90.0]
}

fn test_filter() {
	assert a.filter(it > 4) == [5, 5, 9]
	assert a.filter(it < 4) == [1, 2]

	assert a.filter(|x| x > 4) == [5, 5, 9]
	assert a.filter(|x| x < 4) == [1, 2]
}

fn test_any() {
	assert a.any(it > 4)
	assert !a.any(it > 40)

	assert a.any(|x| x > 4)
	assert !a.any(|x| x > 40)
}

fn test_all() {
	assert !a.all(it > 4)
	assert a.all(it < 40)

	assert !a.all(|x| x > 4)
	assert a.all(|x| x < 40)
}

fn each(a []int, cb fn (x int)) {
	for x in a {
		cb(x)
	}
}

fn test_using_lambda_expr_that_does_not_return_as_cb() {
	each(a, fn (x int) {
		println(x)
	})
	each(a, |x| println(x))
	each(a, |x| dump(x))
}
