module types

import os
import v.parser
import v.pref

fn dependency_checker(call string, parallel bool) !TypeChecker {
	return dependency_checker_source('module main\nimport dep\nfn main() { println(dep.${call}(dep.Item{})) }\n', parallel)
}

const dependency_error_source = 'module dep\npub struct Item {\npub:\n\tname string\n}\npub fn describe(item Item) string { return item.missing }\npub fn rename(item Item) Item { item.name = "renamed"; return item }\npub fn (item Item) renamed() Item { item.name = "renamed"; return item }\npub fn wrapper(item Item) Item { return rename(item) }\npub fn unused() { unused_value := 1 }\npub fn unused_callback() int { return "invalid" }\npub struct FieldItem {\npub:\n\trenamed int\n}\npub fn (item FieldItem) renamed() int { return "invalid" }\n'

fn dependency_checker_source(source string, parallel bool) !TypeChecker {
	root := os.join_path(os.vtmp_dir(), 'dependency_errors_${os.getpid()}_${parallel}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	dep := os.join_path(root, 'dep.v')
	main := os.join_path(root, 'main.v')
	os.write_file(dep, dependency_error_source)!
	os.write_file(main, source)!
	return check_dependency_files([dep, main], [main], parallel)
}

fn check_dependency_files(paths []string, diagnostic_paths []string, parallel bool) TypeChecker {
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_files(paths)
	mut tc := TypeChecker.new(a)
	for path in diagnostic_paths {
		tc.diagnostic_files[path] = true
	}
	tc.collect(a)
	tc.check_semantics_opt(parallel)
	return tc
}

@[unsafe]
fn test_dependency_function_values_and_transitive_calls_keep_their_errors() {
	root := os.join_path(os.vtmp_dir(), 'dependency_reachability_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := {
		'local_value':      'fn check() { f := dep.rename; println(f(dep.Item{})) }'
		'argument':         'fn apply(f fn (dep.Item) dep.Item) dep.Item { return f(dep.Item{}) }
fn check() { println(apply(dep.rename)) }'
		'field':            'struct Holder { cb fn (dep.Item) dep.Item = unsafe { nil } }
fn check() { holder := Holder{ cb: dep.rename }; println(holder.cb(dep.Item{})) }'
		'transitive_value': 'fn check() { f := dep.wrapper; println(f(dep.Item{})) }'
		'method_value':     'fn check() { item := dep.Item{}; f := item.renamed; println(f()) }'
		'transitive_call':  'fn check() { println(dep.wrapper(dep.Item{})) }'
	}
	mut dependencies := []string{cap: cases.len}
	mut programs := []string{cap: cases.len + 1}
	mut calls := []string{cap: cases.len}
	for name, source in cases {
		// Separate dependency modules make each reachability check independent.
		dep := 'dep_${name}'
		dep_path := os.join_path(root, '${dep}.v')
		os.write_file(dep_path, dependency_error_source.replace_once('module dep', 'module ${dep}'))!
		dependencies << dep_path
		path := os.join_path(root, '${name}.v')
		entry := 'check_${name}'
		program := source.replace_each(['fn check()', 'fn ${entry}()', 'dep.', '${dep}.'])
		os.write_file(path, 'module main\nimport ${dep}\n${program}\n')!
		programs << path
		calls << '${entry}()'
	}
	main := os.join_path(root, 'main.v')
	os.write_file(main, 'fn main() { ${calls.join('; ')} }\n')!
	programs << main
	for parallel in [false, true] {
		tc := check_dependency_files([...dependencies, ...programs], programs, parallel)
		for path in dependencies {
			file := os.file_name(path)
			assert tc.errors.any(os.file_name(it.file) == file && it.msg.contains('immutable')), '${file}: ${tc.errors}'
		}
		assert !tc.errors.any(it.msg.contains('has no field named')), tc.errors.str()
		assert tc.notices.len == 0, tc.notices.str()
	}
}

// Each function shadows the import in its own scope. If any reference keeps the
// dependency callback reachable, checking this program reports its invalid return.
const shadowed_callback_scopes = 'module main
import dep { unused_callback }

fn check_shadowing_local() {
	unused_callback := 42
	println(unused_callback)
}

fn check_shadowing_parameter() {
	f := fn (unused_callback int) int { return unused_callback }
	println(f(42))
}

fn check_shadowing_parameter_with_capture() {
	x := 1
	f := fn [x] (unused_callback int) int { return unused_callback + x }
	println(f(42))
}

fn check_shadowing_capture() {
	unused_callback := 1
	f := fn [unused_callback] (value int) int { return unused_callback + value }
	println(f(42))
}

fn good() int { return 42 }

fn check_shadowing_local_function_value() {
	unused_callback := good
	println(unused_callback())
}

fn check_shadowing_function_parameter() {
	f := fn (unused_callback fn () int) int { return unused_callback() }
	println(f(fn () int { return 42 }))
}

fn main() {
	check_shadowing_local()
	check_shadowing_parameter()
	check_shadowing_parameter_with_capture()
	check_shadowing_capture()
	check_shadowing_local_function_value()
	check_shadowing_function_parameter()
}
'

fn test_shadowed_names_do_not_keep_unused_dependency_functions() {
	for source in [
		'module main\nimport dep as _\nstruct Holder { rename int }\nfn main() { dep := Holder{ rename: 42 }; println(dep.rename) }\n',
		shadowed_callback_scopes,
		'module main\nimport dep { unused_callback }\nfn apply(cb fn (int) int) int { return cb(42) }\nfn main() { println(apply(|unused_callback| unused_callback)) }\n',
		'module main\nimport dep\nfn main() { item := dep.FieldItem{renamed: 42}; println(item.renamed) }\n',
		'module main\nimport dep { unused_callback }\nfn apply(unused_callback fn () int) int { return unused_callback() }\nfn good() int { return 42 }\nfn main() { println(apply(good)) }\n',
	] {
		for parallel in [false, true] {
			tc := dependency_checker_source(source, parallel)!
			assert tc.errors.len == 0, tc.errors.str()
		}
	}
}

fn test_vmodules_callback_errors_are_reported_before_codegen() {
	root := os.join_path(os.vtmp_dir(), 'vmodules_callback_errors_${os.getpid()}')
	modules := os.join_path(root, 'modules')
	app := os.join_path(root, 'app')
	os.mkdir_all(os.join_path(modules, 'dep'))!
	os.mkdir_all(app)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(modules, 'dep', 'dep.v'), 'module dep\npub struct Item {\npub:\n\tname string\n}\npub fn rename(item Item) Item { item.name = "renamed"; return item }\n')!
	main := os.join_path(app, 'main.v')
	os.write_file(main, 'import dep\nfn apply(f fn (dep.Item) dep.Item) dep.Item { return f(dep.Item{}) }\nfn main() { println(apply(dep.rename)) }\n')!
	mut process := os.new_process(@VEXE)
	process.set_args(['-nocache', '-check', main])
	mut environment := os.environ()
	environment['VMODULES'] = modules
	process.set_environment(environment)
	process.set_redirect_stdio()
	process.run()
	process.wait()
	output := process.stdout_slurp() + process.stderr_slurp()
	assert process.code != 0, output
	assert output.contains('dep.v:') && output.contains('immutable'), output
	assert !output.contains('C compilation error'), output
	process.close()
}

fn test_reachable_dependency_field_errors_are_reported() {
	for parallel in [false, true] {
		tc := dependency_checker('describe', parallel)!
		assert tc.errors.any(it.file.ends_with('dep.v') && it.msg.contains('has no field named')
			&& it.msg.contains('missing')), tc.errors.str()
		assert !tc.errors.any(it.msg.contains('immutable')), tc.errors.str()
		assert tc.notices.len == 0, tc.notices.str()
	}
}
