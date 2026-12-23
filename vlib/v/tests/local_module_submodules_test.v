import os
import v.cmdexec

const vexe = @VEXE

fn temp_output_path(root string, name string) string {
	suffix := $if windows { '.exe' } $else { '' }
	return os.join_path(root, name + suffix)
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

fn run_module_submodules(args []string, cwd string) os.Result {
	job := os.getenv('GITHUB_JOB')
	msan := job == 'sanitize-memory-clang'
	asan := job == 'sanitize-address-clang-without-gc'
	mut probe_flags := if msan || asan { ['-gc', 'none'] } else { []string{} }
	$if linux {
		asan_glibc := $if glibc ? { asan } $else { false }
		if msan || asan_glibc {
			// Match host inference's define order so the builds share the module cache.
			probe_flags << '-glibc'
		}
	}
	return cmdexec.run_in_merged_with_env(vexe, [...probe_flags, ...args], cwd, {
		'VCOLORS': 'never'
	})
}

fn test_local_module_submodules_compile_from_main_file() {
	basepath := project_path()
	out_name := temp_output_path(basepath, 'local_module_submodules_main')
	res := run_module_submodules(['-o', out_name, 'main.v'], basepath)
	assert res.exit_code == 0, res.output
}

// The file path variants check module resolution. The directory case links the project.
fn assert_submodules_selected(target string, cwd string) {
	res := run_module_submodules(['-no-builtin', '-print-v-files', target], cwd)
	assert res.exit_code == 0, res.output
	selected := res.output.replace('\\', '/').split_into_lines()
	basepath := issue_24649_project_path()
	for relative in ['running_my_math.v', 'confy/confy.v', 'confy/marshalers/json.v',
		'my_math/floating.v', 'my_math/my_integer/integer.v'] {
		source := os.join_path(basepath, relative).replace('\\', '/')
		assert source in selected, '${target}: ${res.output}'
	}
}

fn test_issue_24649_submodules_compile_from_main_file() {
	assert_submodules_selected('running_my_math.v', issue_24649_project_path())
}

fn test_issue_24649_submodules_compile_from_dot_slash_main_file() {
	assert_submodules_selected('./running_my_math.v', issue_24649_project_path())
}

// The directory entry point compiles both the interface and arithmetic probes.
fn test_local_submodules_compile_from_project_dir() {
	basepath := issue_24649_project_path()
	out_name := temp_output_path(basepath, 'issue_24649_local_module_submodules_dir')
	res := run_module_submodules(['-o', out_name, '.'], basepath)
	assert res.exit_code == 0, res.output
}

fn test_issue_24649_submodules_compile_from_absolute_main_file() {
	basepath := issue_24649_project_path()
	target := os.join_path(basepath, 'running_my_math.v')
	assert_submodules_selected(target, os.dir(basepath))
}
