module capi

import os
import rand
import v.cmdexec

fn test_generated_surface_builds_as_shared_library() {
	workdir := os.join_path(os.vtmp_dir(), 'v_capi_build_${rand.ulid()}')
	os.mkdir_all(workdir) or {
		assert false, 'cannot create workdir: ${err.msg()}'
		return
	}
	defer {
		os.rmdir_all(workdir) or {}
	}
	source := 'module capitest

pub struct Counter {
pub:
	start int
}

// add returns a + b.
pub fn add(a int, b int) int {
	return a + b
}

pub fn (c &Counter) next() int {
	return c.start + 1
}
'
	os.write_file(os.join_path(workdir, 'capitest.v'), source) or {
		assert false, 'cannot write module: ${err.msg()}'
		return
	}
	m := collect_model(workdir, '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	wrappers, _ := generate_wrappers(m, mut warnings)
	os.write_file(os.join_path(workdir, 'capi_generated.v'), wrappers) or {
		assert false, 'cannot write wrappers: ${err.msg()}'
		return
	}
	os.write_file(os.join_path(workdir, 'capi_generated.c.v'), generate_runtime(m)) or {
		assert false, 'cannot write runtime: ${err.msg()}'
		return
	}
	mut args := [@VEXE, '-shared', '-enable-globals', '-nocache']
	if os.user_os() == 'windows' {
		args << '-cflags'
		args << '-Wl,--export-all-symbols'
	}
	lib_name := if os.user_os() == 'windows' { 'capitest.dll' } else { 'libcapitest.so' }
	args << '-o'
	args << os.join_path(workdir, lib_name)
	args << workdir
	res := cmdexec.run(@VEXE, args[1..])
	assert res.exit_code == 0, 'shared build failed: ${res.output}'
	assert os.is_file(os.join_path(workdir, lib_name)), 'shared library was not produced'
}

fn test_c_scalar_roundtrip_above_32_bits() {
	workdir := os.join_path(os.vtmp_dir(), 'v_capi_roundtrip_${rand.ulid()}')
	os.mkdir_all(workdir) or {
		assert false, 'cannot create workdir: ${err.msg()}'
		return
	}
	defer {
		os.rmdir_all(workdir) or {}
	}
	module_dir := os.join_path(workdir, 'capitest')
	os.mkdir_all(module_dir) or {
		assert false, 'cannot create module dir: ${err.msg()}'
		return
	}
	os.write_file(os.join_path(module_dir, 'capitest.v'), 'module capitest

pub fn identity(n int) int {
	return n
}
') or {
		assert false, 'cannot write module: ${err.msg()}'
		return
	}
	m := collect_model_qualified(module_dir, 'capitest', 'capitest') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	wrappers, infos := generate_wrappers(m, mut warnings)
	// A combined build puts the wrappers in main, which calls the source
	// module through its qualifier.
	combined := 'module main\n\nimport capitest\n' + wrappers.all_after('module main\n')
	os.write_file(os.join_path(workdir, 'capi_generated.v'), combined) or {
		assert false, 'cannot write wrappers: ${err.msg()}'
		return
	}
	os.write_file(os.join_path(workdir, 'capi_runtime.c.v'), generate_runtime_for(m, 'main',
		m.prefix)) or {
		assert false, 'cannot write runtime: ${err.msg()}'
		return
	}
	forward := workdir.replace('\\', '/')
	os.write_file(os.join_path(workdir, 'roundtrip.c'), '#include <stdint.h>

extern int64_t ${infos[0].c_name}(int64_t);

int64_t capi_roundtrip(void) {
	return ${infos[0].c_name}(INT64_C(5000000000));
}
') or {
		assert false, 'cannot write C consumer: ${err.msg()}'
		return
	}
	os.write_file(os.join_path(workdir, 'roundtrip.c.v'), 'module main

#include "${forward}/roundtrip.c"

fn C.capi_roundtrip() i64

fn main() {
	println(C.capi_roundtrip())
}
') or {
		assert false, 'cannot write V consumer: ${err.msg()}'
		return
	}
	app := os.join_path(workdir, if os.user_os() == 'windows' { 'app.exe' } else { 'app' })
	res := cmdexec.run(@VEXE, ['-enable-globals', '-nocache', '-o', app, workdir])
	assert res.exit_code == 0, 'roundtrip build failed: ${res.output}'
	run := cmdexec.run(app, [])
	assert run.exit_code == 0, 'roundtrip run failed: ${run.output}'
	assert run.output.trim_space() == '5000000000', run.output
}
