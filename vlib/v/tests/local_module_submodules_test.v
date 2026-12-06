import os
import v.cmdexec

const vexe = @VEXE

fn temp_output_path(name string) string {
	$if windows {
		return os.join_path(os.vtmp_dir(), '${name}.exe')
	}
	return os.join_path(os.vtmp_dir(), name)
}

fn project_path() string {
	return os.join_path(os.real_path(os.vtmp_dir()), 'local_module_submodules_${os.getpid()}')
}

fn issue_24649_project_path() string {
	return os.join_path(os.real_path(os.vtmp_dir()), 'issue_24649_local_module_submodules_${os.getpid()}')
}

fn testsuite_begin() {
	write_local_module_submodules_project()
	write_issue_24649_project()
}

fn testsuite_end() {
	os.rmdir_all(project_path()) or {}
	os.rmdir_all(issue_24649_project_path()) or {}
}

const marshaler_imports = 'import confy\nimport confy.marshalers\n'
const marshaler_probe = 'fn check_marshaler() {
	mut marshaler := marshalers.JSON{}
	load(mut marshaler)
}

fn load(mut marshaler confy.Marshaler) {
	marshaler.load()
}
'

fn write_local_module_submodules_project() {
	basepath := project_path()
	write_marshaler_modules(basepath)
	os.write_file(os.join_path(basepath, 'main.v'), 'module main\n\n${marshaler_imports}\n${marshaler_probe}\nfn main() { check_marshaler() }\n') or {
		panic(err)
	}
}

fn write_marshaler_modules(basepath string) {
	os.mkdir_all(os.join_path(basepath, 'confy', 'marshalers')) or { panic(err) }
	os.write_file(os.join_path(basepath, 'confy', 'confy.v'),
		['module confy', '', 'pub interface Marshaler {', '\tmut:', '\t\tload()', '}'].join('\n') +
			'\n') or { panic(err) }
	os.write_file(os.join_path(basepath, 'confy', 'marshalers', 'json.v'),
		['module marshalers', '', 'pub struct JSON {}', '', 'pub fn (mut j JSON) load() {}'].join('\n') +
			'\n') or { panic(err) }
}

fn write_issue_24649_project() {
	basepath := issue_24649_project_path()
	write_marshaler_modules(basepath)
	os.mkdir_all(os.join_path(basepath, 'my_math', 'my_integer')) or { panic(err) }
	os.write_file(os.join_path(basepath, 'running_my_math.v'), 'module main

${marshaler_imports}import my_math
import my_math.my_integer

${marshaler_probe}
fn main() {
	check_marshaler()
	a := 34.5
	b := 13.2
	println("La suma de a y b es \${my_math.addition(a, b)}")
	println("La suma entera de a y b es \${my_integer.addition(a, b)}")
}
') or { panic(err) }
	os.write_file(os.join_path(basepath, 'my_math', 'floating.v'),
		['module my_math', '', 'pub fn addition(x f64, y f64) f64 {', '\treturn x +
		y', '}'].join('\n') +
			'\n') or { panic(err) }
	os.write_file(os.join_path(basepath, 'my_math', 'my_integer', 'integer.v'),
		['module my_integer', '', 'pub fn addition(x f64, y f64) int {', '\treturn int(x +
		y)', '}'].join('\n') +
			'\n') or { panic(err) }
}

fn compile_module_submodules(target string, out_name string, cwd string) os.Result {
	probe_flags := if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
		$if linux {
			// The Ubuntu runner uses glibc. Reuse that choice for each probe.
			['-gc', 'none', '-d', 'glibc']
		} $else {
			['-gc', 'none']
		}
	} else {
		[]string{}
	}
	return cmdexec.run_in_merged_with_env(vexe, [...probe_flags, '-o', out_name, target], cwd, {
		'VCOLORS': 'never'
	})
}

fn test_local_module_submodules_compile_from_main_file() {
	out_name := temp_output_path('local_module_submodules_main')
	os.rm(out_name) or {}
	defer {
		os.rm(out_name) or {}
	}
	res := compile_module_submodules('main.v', out_name, project_path())
	assert res.exit_code == 0, res.output
}

fn test_issue_24649_submodules_compile_from_main_file() {
	basepath := issue_24649_project_path()
	out_name := temp_output_path('issue_24649_local_module_submodules_main')
	os.rm(out_name) or {}
	defer {
		os.rm(out_name) or {}
	}
	res := compile_module_submodules('running_my_math.v', out_name, basepath)
	assert res.exit_code == 0, res.output
}

fn test_issue_24649_submodules_compile_from_dot_slash_main_file() {
	basepath := issue_24649_project_path()
	out_name := temp_output_path('issue_24649_local_module_submodules_dot_main')
	os.rm(out_name) or {}
	defer {
		os.rm(out_name) or {}
	}
	res := compile_module_submodules('./running_my_math.v', out_name, basepath)
	assert res.exit_code == 0, res.output
}

// The directory entry point compiles both the interface and arithmetic probes.
fn test_local_submodules_compile_from_project_dir() {
	basepath := issue_24649_project_path()
	out_name := temp_output_path('issue_24649_local_module_submodules_dir')
	os.rm(out_name) or {}
	defer {
		os.rm(out_name) or {}
	}
	res := compile_module_submodules('.', out_name, basepath)
	assert res.exit_code == 0, res.output
}

fn test_issue_24649_submodules_compile_from_absolute_main_file() {
	basepath := issue_24649_project_path()
	out_name := temp_output_path('issue_24649_local_module_submodules_abs_main')
	os.rm(out_name) or {}
	defer {
		os.rm(out_name) or {}
	}
	target := os.join_path(basepath, 'running_my_math.v')
	res := compile_module_submodules(target, out_name, os.dir(basepath))
	assert res.exit_code == 0, res.output
}
