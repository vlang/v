import os
import v.cmdexec
import v.eval

fn test_android_print_keeps_its_prototype_with_system_headers() {
	root := os.join_path(os.vtmp_dir(), 'android_print_declaration_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	output := os.join_path(root, 'main.c')
	for system_headers in [false, true] {
		prefix := if system_headers { '#include <stdlib.h>\nfn C.rand() i32\n' } else { '' }
		value := if system_headers { 'C.rand()' } else { '42' }
		os.write_file(source, 'module main\n${prefix}
fn main() {
	value := ${value}
	println("value: \${value}")
	eprintln("value: \${value}")
}
')!
		for arch in ['arm64', 'arm32', 'amd64'] {
			generated := cmdexec.run_in_merged_with_env(@VEXE,
				['-nocache', '-os', 'android', '-arch', arch, '-gc', 'none', '-o', output, source], '', {
					'VEXE':   @VEXE
					'VFLAGS': ''
				})
			assert generated.exit_code == 0, generated.output
			code := os.read_file(output)!
			declarations := code.split_into_lines().filter(it.starts_with('i32 android_print('))
			assert declarations.len == 1, '${arch}, system_headers=${system_headers}: ${declarations}'
			declaration := declarations[0]
			assert declaration.contains('void*') && declaration.contains('const char*')
			assert declaration.ends_with('...);'), declaration
			declaration_pos := code.index(declaration) or { panic('missing declaration') }
			for stream in ['stdout', 'stderr'] {
				call_pos := code.index('android_print(${stream},') or {
					panic('missing ${stream} call')
				}
				assert declaration_pos < call_pos
			}
		}
	}
}

fn test_eval_implicit_void_result_returns_success() {
	mut e := eval.create()
	e.run_text('
fn success() ! {}
fn nested() ! { success()! }
fn explicit() ! { return }
fn failure() ! { return error("expected") }
fn main() {
	success() or { panic(err) }
	nested() or { panic(err) }
	explicit() or { panic(err) }
	callback := fn () ! { success()! }
	callback() or { panic(err) }
	mut failed := false
	failure() or { failed = true; assert err.msg() == "expected" }
	assert failed
}
') or { panic(err) }
}
