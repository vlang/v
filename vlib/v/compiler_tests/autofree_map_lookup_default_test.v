// vtest ownership
import os
import v.tempname

fn test_map_struct_lookup_defaults_do_not_leak() {
	check_lookup('map_lookup_default', [[]string{}, ['-autofree', '-d', 'release_copies']])!
}

fn test_map_pointer_lookup_only_drops_missing_entries() {
	check_autofree_lookup('map_pointer_fallback')!
}

// Moving a value out of a map clears only its own entry.
fn test_moving_an_entry_keeps_the_map() {
	check_lookup('map_entry_move', [['-ownership']])!
	check_autofree_lookup('map_entry_move')!
}

// With `-autofree`, a map returned by a call is destroyed right after the lookup. As in
// check_lookup, the outer VFLAGS reach the build, so the AddressSanitizer CI step checks it.
fn test_address_of_map_entry_outlives_a_temporary_map() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_missing_key_address_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/map_missing_key_address.vv'),
		source)!
	program := os.join_path(root, $if windows { 'program.exe' } $else { 'program' })
	// V refuses `-prod` with tcc, which the outer VFLAGS can select.
	optimize := if os.getenv('VFLAGS').contains('tcc') { []string{} } else { ['-prod'] }
	build := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', ...optimize, '-autofree',
		'-o', program, source])
	assert build.exit_code == 0, build.output
	out := os.exec([program])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == 'ok', out.output
}

// A value copied out of a temporary map stays a local of its block unless its address
// is taken: only then is it declared at the start of the function.
fn test_a_copy_from_a_temporary_map_is_declared_where_it_is_read() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_copy_decl_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	// Read a scalar from a map returned by value. A lookup on a map parameter
	// does not need a copy and would leave the assertion below unexercised.
	os.write_file(source, "fn numbers() map[string]int {
	return {
		'present': 7
	}
}

fn main() {
	value := unsafe { numbers()['present'] }
	assert value == 7
}
")!
	c_file := os.join_path(root, 'main.c')
	build := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-autofree', '-o', c_file,
		source])
	assert build.exit_code == 0, build.output
	// `T name = *(T*)(ptr);` declares the copy where it is read; a copy declared earlier
	// shows `name = *(T*)(ptr);` after `;`, `{` or `}`.
	words := os.read_file(c_file)!.fields()
	mut declared_where_read := false
	for i := 1; i + 2 < words.len; i++ {
		if words[i].starts_with('__map_index_value_') && words[i + 1] == '='
			&& words[i + 2].starts_with('*(') {
			declared_where_read = declared_where_read
				|| words[i - 1].bytes().all(it.is_letter() || it.is_digit() || it == `_`)
		}
	}
	assert declared_where_read
}

const autofree_lookup_root = os.join_path(os.vtmp_dir(), 'autofree_map_lookup_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(autofree_lookup_root) or {}
}

// Share the two -autofree builds, but run each heap check in its own process.
fn check_autofree_lookup(fixture string) ! {
	source := os.join_path(autofree_lookup_root, 'main.c.v')
	if !os.is_file(source) {
		os.mkdir_all(autofree_lookup_root)!
		data := os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata')
		pointer := os.read_file(os.join_path(data, 'map_pointer_fallback.vv'))!
		entry := os.read_file(os.join_path(data, 'map_entry_move.vv'))!
		os.write_file(source, pointer.replace_once('fn main()', 'fn check_pointer()') + '\n' +
			entry.replace_once('fn main()', 'fn check_entry()') + '
fn main() {
	match arguments()[1] {
		"map_pointer_fallback" { check_pointer() }
		"map_entry_move" { check_entry() }
		else { panic("unknown map lookup case") }
	}
}
')!
	}
	run_lookup(source, [['-autofree']], [fixture])
}

fn check_lookup(fixture string, modes [][]string) ! {
	root := os.join_path(os.vtmp_dir(), '${fixture}_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/${fixture}.vv'),
		source)!
	run_lookup(source, modes, [])
}

// run_lookup starts the builds one at a time from the test's own thread: under
// `-fsanitize=address`, the default GC gives wrong results in worker threads (vlang/v#35866).
fn run_lookup(source string, modes [][]string, args []string) {
	root := os.dir(source)
	mut commands := [][]string{}
	for flags in modes {
		for mode in [['-no-parallel'], []string{}] {
			output := os.join_path(root, 'program_${commands.len}' + $if windows { '.exe' } $else { '' })
			if os.is_file(output) {
				commands << [output, ...args]
				continue
			}
			commands << [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
				'none', '-d', 'track_heap', ...flags, ...mode, '-o', output, 'run', source, ...args]
		}
	}
	results := commands.map(os.exec(it))
	for i, out in results {
		assert out.exit_code == 0, '${commands[i]}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${commands[i]}: ${out.output}'
	}
}
