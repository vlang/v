module fastc

import os
import v.cmdexec
import v.pref

const fastc_global_option_interface_source = r'module main
interface Clipboard {
	text() string
}
struct Fake {}
fn (f Fake) text() string {
	return "fake"
}
__global g_override = ?Clipboard(none)
__global g_err = ?IError(none)
fn current() string {
	if override := g_override {
		return override.text()
	}
	return "system"
}
fn current_error() string {
	if e := g_err {
		return e.msg()
	}
	return "no error"
}
fn main() {
	println(current())
	g_override = Fake{}
	println(current())
	println(current_error())
	g_err = error("boom")
	println(current_error())
}
'

fn fastc_global_option_interface_assignment(generated string, name string) string {
	lines := generated.split_into_lines().filter(it.trim_space().starts_with('${name}='))
	assert lines.len == 1, generated
	return lines[0]
}

// A concrete value assigned to a `__global` option of an interface type must be
// wrapped as that interface (object plus type id) before it becomes the option
// payload, the same as for an option local (issue #32169).
fn test_fastc_global_option_interface_assignment_boxes_interface_payload() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	prefs.enable_globals = true
	generated := generate(fastc_global_option_interface_source, 'global_option_interface.v',
		prefs) or { panic(err) }
	override := fastc_global_option_interface_assignment(generated, 'g_override')
	assert override.contains('._typ=__v_typeid_Fake'), override
	assert override.contains('sizeof(Clipboard)'), override
}

// The full build also checks that an `IError` assigned to a `?IError` global is its
// payload, not an error state; `generate` alone has no builtin `error()`.
fn test_fastc_global_option_interface_assignment_runs() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_global_option_interface_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), fastc_global_option_interface_source) or {
		panic(err)
	}
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-gc', 'none',
		'-nocache', '-cc', 'clang', '-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['system', 'fake', 'no error', 'boom'], run.output
}
