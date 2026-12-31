import os

const string_modes = [['-no-parallel'], []string{}]

fn run_string_modes(source string, flags []string) []os.Result {
	mut jobs := []thread os.Result{cap: string_modes.len}
	for mode in string_modes {
		name := if mode.len == 0 { 'parallel' } else { 'serial' }
		output := os.join_path(os.dir(source), name)
		jobs << spawn os.exec([@VEXE, '-nocache', ...flags, ...mode, '-o', output, 'run', source])
	}
	return jobs.wait()
}

fn test_ownership_stdlib_string_calls_preserve_borrowed_arguments() {
	root := os.join_path(os.vtmp_dir(), 'ownership_stdlib_string_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import encoding.utf8
import os
import strconv
import strings

struct Command {
	program string
}

fn check_standard_string_readers() ! {
	command := &Command{program: "/tmp/example".to_owned()}
	program := command.program
	assert os.is_abs_path(program)
	assert os.is_abs_path(program)
	_ = os.exists(program)
	assert os.join_path(program, "child") == "/tmp/example/child"
	assert program == "/tmp/example"
	value := "42".to_owned()
	assert strconv.parse_uint(value, 10, 64)! == 42
	assert strconv.parse_int(value, 10, 64)! == 42
	assert value == "42"
	assert utf8.validate_str(value)
	assert value == "42"
	mut builder := strings.new_builder(8)
	builder.write_string(value)
	builder.write_string(value)
	assert builder.str() == "4242"
	assert value == "42"
	replacement := "description".to_owned()
	assert "TOKEN".replace("TOKEN", replacement) == "description"
	assert "TOKEN".replace("TOKEN", replacement) == "description"
	assert replacement == "description"
	println("readers")
}

fn check_file_operations() ! {
	path := @FILE.to_owned()
	resolved := os.real_path(path)
	assert resolved.len > 0
	assert os.file_ext(path) == ".v"
	contents := os.read_file(path)!
	assert contents.len > 0
	assert path == @FILE
	resource := os.resource_abs_path("not-present")
	assert resource.len > 0
	folder := os.join_path(os.temp_dir(), "ownership-file-borrows-" + os.getpid().str()).to_owned()
	os.mkdir(folder) or { panic(folder + ": " + err.msg()) }
	os.mkdir_all(folder) or { panic(folder + ": " + err.msg()) }
	assert os.is_dir(folder)
	_ = os.ls(folder)!
	assert folder.len > 0
	missing := os.join_path(folder, "missing").to_owned()
	os.read_bytes(missing) or { assert missing.len > 0 }
	assert missing.len > 0
	normalized := os.norm_path("base/../child".to_owned())
	assert normalized == "child"
	os.mkdir_all(os.join_path(folder, "parent", "child"))!
	assert os.is_dir(os.join_path(folder, "parent", "child"))
	os.walk(folder, fn (child string) { assert child.len > 0 })
	assert folder.len > 0
	os.rmdir_all(folder)!
	println("paths")
}

fn check_nonowning_string_fallbacks() {
	fallback := "fallback".to_owned()
	result := "abc".substr_or(0, 4, fallback.clone())
	assert result == fallback
	assert voidptr(result.str) != voidptr(fallback.str)
	assert "abc".substr_or(0, 2, fallback.clone()) == "ab"
	view := fallback.substr_unsafe(1, 4)
	copied := "abc".substr_or(0, 4, view)
	assert copied == "all"
	assert voidptr(copied.str) != voidptr(view.str)
	assert view == "all"
	literal := "abc".substr_or(0, 4, "literal")
	assert literal == "literal"
	println("fallbacks")
}

fn main() {
	check_standard_string_readers()!
	check_file_operations()!
	check_nonowning_string_fallbacks()
}
')!
	for i, out in run_string_modes(source, ['-ownership', '-d', 'ownership', '-cc', 'clang']) {
		mode := string_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space().split_into_lines() == ['readers', 'paths', 'fallbacks'], out.output
	}
}

fn test_ownership_string_arguments_keep_move_semantics() {
	root := os.join_path(os.vtmp_dir(), 'ownership_string_argument_moves_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	consumer := 'fn exists(value string) bool { return value.len > 0 }
'
	user_body := '
	value := "owned".to_owned()
	assert exists(value)
	println(value)
'
	fallback_body := '
	fallback := "fallback".to_owned()
	result := "abc".substr_or(0, 4, fallback)
	println(result)
	println(fallback)
'
	// Custom flags can limit the number of diagnostics.
	batch := os.getenv('VFLAGS').trim_space() in ['', '-gc none']
	if batch {
		os.write_file(source, consumer + 'fn user_consumer() {${user_body}}
fn returned_fallback() {${fallback_body}}
fn main() {
	user_consumer()
	returned_fallback()
}
')!
	} else {
		os.write_file(source, consumer + 'fn main() {${user_body}}\n')!
	}
	fallback := os.join_path(root, 'fallback.v')
	os.write_file(fallback, 'fn main() {${fallback_body}}\n')!
	mut jobs := []thread os.Result{cap: string_modes.len}
	for mode in string_modes {
		path := if mode.len == 0 { source } else { fallback }
		jobs << spawn string_argument_moves(path, mode)
	}
	results := jobs.wait()
	check_ownership_string_argument_moves(results[0], string_modes[0], ['fallback'])
	check_ownership_string_argument_moves(results[1], string_modes[1], if batch {
		['value', 'fallback']
	} else {
		['value']
	})
	if !batch {
		check_ownership_string_argument_moves(string_argument_moves(fallback, []), [], ['fallback'])
	}
}

fn string_argument_moves(source string, mode []string) os.Result {
	return os.exec([@VEXE, '-nocache', '-ownership', '-d', 'ownership', ...mode, '-check', source])
}

fn check_ownership_string_argument_moves(out os.Result, mode []string, names []string) {
	assert out.exit_code != 0, '${mode}: ${out.output}'
	for name in names {
		assert out.output.contains('use of moved value: `${name}`'), '${mode}: ${name}: ${out.output}'
	}
}

fn test_ownership_cached_utf8_validation_borrows_owned_strings() {
	cc := 'cc'
	if os.exec([cc, '--version']).exit_code != 0 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'ownership_cached_utf8_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	previous_cache := os.getenv_opt('V3CACHE')
	os.setenv('V3CACHE', os.join_path(root, 'cache'), true)
	defer {
		if value := previous_cache {
			os.setenv('V3CACHE', value, true)
		} else {
			os.unsetenv('V3CACHE')
		}
	}
	// Distinct programs share module objects and each still needs checking.
	for name in ['cold', 'warm'] {
		source := os.join_path(root, '${name}.v')
		executable := os.join_path(root, name + if os.user_os() == 'windows' { '.exe' } else { '' })
		os.write_file(source, 'import encoding.utf8

fn main() {
	value := "${name}".to_owned()
	assert utf8.validate_str(value)
	println(value)
}
')!
		build := os.exec([@VEXE, '-ownership', '-gc', 'none', '-cc', cc, '-v', '-o', executable,
			source])
		assert build.exit_code == 0, build.output
		if name == 'warm' {
			assert build.output.split_into_lines().any(it.trim_space().starts_with('.vh files:')
				&& it.replace('\\', '/').contains('/utf8_')), build.output
		}
		run := os.exec([executable])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == name, run.output
	}
}

fn test_autofree_string_slice_receivers_are_released_after_split() {
	root := os.join_path(os.vtmp_dir(), 'autofree_string_slice_receiver_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, r"fn slice_receiver(text string) int {
 parts := text[1..text.len - 1].split(',')
 assert parts.len == 3
 assert parts[0] == 'a' && parts[1] == 'b' && parts[2] == 'c'
 return parts.len
}
fn named_slice_receiver(text string) int {
 slice := text[1..text.len - 1]
 parts := slice.split(',')
 assert slice == 'a,b,c'
 assert parts.len == 3
 assert parts[0] == 'a' && parts[1] == 'b' && parts[2] == 'c'
 return parts.len
}
fn borrowed_view(text string) {
 view := text.clone().substr_unsafe(0, text.len)
 assert view == text
 eprintln('VIEW LIVE')
 // The full-length view starts at the original allocation and can free it.
 unsafe { view.free() }
}
fn main() {
 text := '(a,b,c)'.repeat(1)
 eprintln('BEGIN slice')
 assert slice_receiver(text) == 3
 eprintln('END slice')
 eprintln('BEGIN named_slice')
 assert named_slice_receiver(text) == 3
 eprintln('END named_slice')
 eprintln('BEGIN borrowed_view')
 borrowed_view(text)
 eprintln('END borrowed_view')
 assert text == '(a,b,c)'
}
")!
	for i, out in run_string_modes(source, ['-b', 'c', '-no-retry-compilation', '-autofree', '-gc',
		'none', '-d', 'trace_free']) {
		mode := string_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		// The named receiver is the lifetime control. Buffer growth inside split
		// can add frees beyond the slice, result array, and three result strings.
		slice := autofree_string_receiver_trace(out.output, 'slice')
		named_slice := autofree_string_receiver_trace(out.output, 'named_slice')
		assert named_slice.count('free ptr:') >= 5, '${mode}: ${out.output}'
		assert slice.count('free ptr:') == named_slice.count('free ptr:'), '${mode}: ${out.output}'
		view := autofree_string_receiver_trace(out.output, 'borrowed_view')
		assert !view.all_before('VIEW LIVE').contains('free ptr:'), '${mode}: ${out.output}'
		assert view.all_after('VIEW LIVE').count('free ptr:') == 1, '${mode}: ${out.output}'
	}
}

fn autofree_string_receiver_trace(output string, region string) string {
	return output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
}
