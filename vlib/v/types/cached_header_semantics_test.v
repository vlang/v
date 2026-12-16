module types

import os
import time
import v.parser
import v.pref

struct CachedHeaderCheck {
	errors      []TypeError
	notices     []TypeError
	prototypes  []string
	definitions []string
}

fn check_cached_header_source(source string, extension string, parallel bool, scoped bool) !CachedHeaderCheck {
	old_vjobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '2', true)
	defer {
		if value := old_vjobs {
			os.setenv('VJOBS', value, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	path := 'cached.${extension}'
	mut input := 'module cached\n' + source + '\n'
	// Force the real parallel body-check path rather than its small-input fallback.
	// These are definitions, even in a .vh file, so they must still be checked.
	for i in 0 .. min_parallel_check_items + 8 {
		input += 'pub fn padding_${i}(value int) int { return value }\n'
	}
	mut p := parser.Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	a := p.parse_text(path, input)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut prototypes := []string{}
	mut definitions := []string{}
	for node in a.nodes {
		if node.kind != .fn_decl {
			continue
		}
		if node.is_mut {
			prototypes << node.value
		} else {
			definitions << node.value
		}
	}
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.scope_parallel_check_workers = scoped
	tc.diagnose_unknown_calls = true
	// Deliberately leave diagnostic_files empty: every parsed file is checked.
	// Filtering diagnostics to a selected .v file would hide the regression.
	was_parallel := tc.check_semantics_opt(parallel)
	// Parallel checking used to abort under Boehm GC's interior-pointer scanning
	// on Windows; fixed in feaac2e (fix #28896), so it now behaves like every
	// other OS instead of being forced serial here.
	assert was_parallel == parallel
	return CachedHeaderCheck{
		errors:      tc.errors.clone()
		notices:     tc.notices.clone()
		prototypes:  prototypes
		definitions: definitions
	}
}

fn test_cached_header_prototypes_have_no_body_diagnostics() {
	source := 'pub struct Box {
	value int
}
pub fn answer() int
fn text(unused string) string
pub fn pair(unused int) (int, string)
fn nothing(unused int)
pub fn (b Box) lookup(unused int) int
pub fn (left Box) + (right Box) Box
pub fn append(mut values []int) int
pub fn generic[T](unused T) T
@[noreturn]
fn stop(unused int)
'
	for parallel in [false, true] {
		for scoped in [false, true] {
			result := check_cached_header_source(source, 'vh', parallel, scoped)!
			assert result.prototypes == ['answer', 'text', 'pair', 'nothing', 'Box.lookup', 'Box.+',
				'append', 'generic', 'stop']
			assert result.definitions.len == min_parallel_check_items + 8
			assert result.errors.len == 0, result.errors.str()
			assert result.notices.len == 0, result.notices.str()
		}
	}
}

fn test_cached_header_and_source_definitions_still_require_returns() {
	source := 'pub struct Box { value int }
pub fn (left Box) + (right Box) Box {}
fn falls_through(unused int) int {}
pub fn good(value int) int { return value }
pub fn uses_mut(mut values []int) int { values << 1 }
'
	for extension in ['v', 'vh'] {
		for parallel in [false, true] {
			for scoped in [false, true] {
				result := check_cached_header_source(source, extension, parallel, scoped)!
				assert result.prototypes.len == 0
				assert result.definitions.len == min_parallel_check_items + 12
				assert result.errors.any(it.msg == 'missing return at end of function `falls_through`'), result.errors.str()
				// A mutable parameter does not make its function a bodyless prototype.
				assert result.errors.any(it.msg == 'missing return at end of function `uses_mut`'), result.errors.str()
				assert result.notices.any(it.msg == 'unused parameter: `unused`'), result.notices.str()
				assert result.errors.any(it.msg == 'missing return at end of function `+`'), result.errors.str()
				assert result.errors.len == 3, result.errors.str()
			}
		}
	}
}

fn test_cached_header_prototype_parameters_are_still_validated() {
	for parallel in [false, true] {
		for scoped in [false, true] {
			result := check_cached_header_source('pub fn duplicate(value int, value int) int\n',
				'vh', parallel, scoped)!
			assert result.prototypes == ['duplicate']
			assert result.errors.any(it.msg == 'redefinition of parameter `value`'), result.errors.str()
			assert !result.errors.any(it.msg.contains('missing return at end of function')), result.errors.str()
			assert !result.notices.any(it.msg.starts_with('unused parameter:')), result.notices.str()
		}
	}
}

fn test_cached_header_prototypes_still_supply_callable_signatures() {
	for parallel in [false, true] {
		for scoped in [false, true] {
			for argument in ['42', '"wrong"'] {
				source := 'fn cached_value(value int) int\n' +
					'pub fn caller() int { return cached_value(${argument}) }\n'
				result := check_cached_header_source(source, 'vh', parallel, scoped)!
				assert result.prototypes == ['cached_value']
				assert 'caller' in result.definitions
				if argument == '42' {
					assert result.errors.len == 0, result.errors.str()
				} else {
					assert result.errors.any(it.kind == .call_arg_mismatch), result.errors.str()
				}
				assert !result.errors.any(it.msg.contains('missing return at end of function')), result.errors.str()
				assert !result.notices.any(it.msg.starts_with('unused parameter:')), result.notices.str()
			}
		}
	}
}

enum DuplicateFnCheckMode {
	serial
	scoped_serial
	parallel
	scoped_parallel
	selected
	reachable
}

struct DuplicateFnCase {
	name    string
	sources []string
}

fn duplicate_fn_check_modes() []DuplicateFnCheckMode {
	return [.serial, .scoped_serial, .parallel, .scoped_parallel, .selected, .reachable]
}

fn check_duplicate_fn_source(sources []string, mode DuplicateFnCheckMode, padding int) ![]TypeError {
	old_vjobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '2', true)
	defer {
		if value := old_vjobs {
			os.setenv('VJOBS', value, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	root := os.join_path(os.vtmp_dir(), 'v3 duplicate functions ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	mut paths := []string{cap: sources.len}
	for source_idx, source in sources {
		path := os.join_path(root, 'input_${source_idx}.v')
		mut input := 'module duplicates\n' + source + '\n'
		if source_idx == 0 {
			input += 'fn entry() {}\n'
			// Exercise both the small-input fallback and actual worker dispatch.
			for i in 0 .. padding {
				input += 'fn padding_${i}(value int) int { return value }\n'
			}
		}
		os.write_file(path, input)!
		paths << path
	}
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_files(paths)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.scope_parallel_check_workers = mode in [.scoped_serial, .scoped_parallel]
	tc.diagnose_unknown_calls = true
	match mode {
		.selected {
			// Duplicates must be rejected even when their bodies are not selected.
			tc.check_semantics_selected({
				'entry': true
			})
		}
		.reachable {
			tc.check_semantics_reachable({
				'entry': true
			})
		}
		else {
			want_parallel := mode in [.parallel, .scoped_parallel]
			was_parallel := tc.check_semantics_opt(want_parallel)
			// Parallel checking used to abort under Boehm GC's interior-pointer scanning
			// on Windows; fixed in feaac2e (fix #28896), so it now behaves like every
			// other OS instead of being forced serial here.
			assert was_parallel == (want_parallel && padding >= min_parallel_check_items)
		}
	}
	return tc.errors.clone()
}

fn test_duplicate_functions_are_rejected_by_all_semantic_paths() {
	cases := [
		DuplicateFnCase{
			name:    'lighten'
			sources: ['fn lighten(value int) int { return value + 1 }\nfn lighten(value int) int { return value + 2 }\n']
		},
		DuplicateFnCase{
			name:    'lighten'
			sources: ['fn lighten(value int) int { return value }\nfn lighten(value string) string { return value }\n']
		},
		DuplicateFnCase{
			name:    'Shade.lighten'
			sources: [
				'struct Shade {}\nfn (s Shade) lighten(value int) int { return value + 1 }\n',
				'fn (s Shade) lighten(value int) int { return value + 2 }\n',
			]
		},
	]
	for test_case in cases {
		for mode in duplicate_fn_check_modes() {
			for padding in [0, min_parallel_check_items + 8] {
				errors := check_duplicate_fn_source(test_case.sources, mode, padding)!
				context := '${test_case.name}, ${mode}, padding=${padding}: ${errors}'
				builders := errors.filter(it.severity == 'builder error:')
				assert builders.len == 1, context
				assert builders[0].kind == .duplicate_decl, context
				assert builders[0].msg == 'redefinition of function `${test_case.name}`', context
				conflicts := errors.filter(it.severity == 'conflicting declaration:')
				assert conflicts.len == 2, context
				assert conflicts.all(it.node_value == test_case.name), context
				if test_case.sources.len == 1 {
					assert conflicts[0].pos.id == conflicts[1].pos.id, context
				} else {
					assert conflicts[0].pos.id != conflicts[1].pos.id, context
				}
				assert conflicts[0].pos.offset != conflicts[1].pos.offset, context
				assert errors.len == 3, context
			}
		}
	}
}

fn test_duplicate_fn_check_keeps_distinct_receivers_and_c_declarations_valid() {
	source := 'struct Shade {}\nstruct OtherShade {}\nfn lighten(value int) int { return value }\nfn (s Shade) lighten(value int) int { return value }\nfn (s OtherShade) lighten(value int) int { return value }\nfn C.duplicate_fn_probe(value int) int\nfn C.duplicate_fn_probe(value int) int\n'
	for mode in duplicate_fn_check_modes() {
		errors := check_duplicate_fn_source([source], mode, min_parallel_check_items + 8)!
		assert errors.len == 0, '${mode}: ${errors}'
	}
}

fn test_duplicate_fn_check_accepts_backend_and_arch_source_overrides() {
	root := os.join_path(os.vtmp_dir(), 'v3 source overrides ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	files := [
		os.join_path(root, 'sample.v'),
		os.join_path(root, 'sample.arm64.v'),
		os.join_path(root, 'sample.c.v'),
	]
	for i, file in files {
		os.write_file(file, 'module overrides\nfn selected() int { return ${i} }\n')!
	}
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_files(files)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
}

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

fn test_local_fixed_array_shadowing_global_cannot_escape() {
	root := os.join_path(os.vtmp_dir(), 'global_borrow_shadow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'module main
__global values = [3, 5]!
fn main() {
	values := [7, 9]!
	pointer := &values[0]
	_ = pointer
}
')!
	for flags in ['', '-no-parallel -nocache'] {
		result := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), '-enable-globals',
			'-check', root])
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot reference fixed array'), result.output
	}
}

fn test_cast_fixed_array_borrow_can_be_passed_to_a_call() {
	root := os.join_path(os.vtmp_dir(), 'cast_borrow_call_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'module main
fn use_ptr(p voidptr) bool { return p != unsafe { nil } }
fn use_addr(a u64) bool { return a != 0 }
fn main() {
	mut raw := [4]u8{}
	_ = use_ptr(voidptr(&raw[0]))
	_ = use_addr(u64(&raw[1]) + 2)
}
')!
	for flags in ['', '-no-parallel -nocache'] {
		result := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), '-check', root])
		assert result.exit_code == 0, result.output
	}
}
