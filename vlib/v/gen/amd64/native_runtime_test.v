module amd64

import os
import v.flat
import v.parser
import v.pref
import v.ssa
import v.types

fn test_native_startup_initializes_globals_before_module_init() {
	$if linux && amd64 {
		run_native_runtime_fixture('startup', 'module main
fn C.exit(int)
struct StartupValues { first i64 second i64 third i64 }
__global startup_text = "initialized"
__global startup_values = StartupValues{first: 3, second: 5, third: 7}
__global startup_numbers = [11, 13]
__global startup_number = 17
__global startup_bytes = [128]u8{}
fn init() {
	startup_number += 19
	startup_bytes[0] = u8(7)
	startup_bytes[127] = u8(9)
}
fn main() {
	if startup_text != "initialized" { C.exit(1) }
	values := startup_values
	if values.first != 3 || values.second != 5 || values.third != 7 { C.exit(2) }
	if startup_numbers.len != 2 || startup_numbers[0] != 11 || startup_numbers[1] != 13 { C.exit(3) }
	if startup_number != 36 { C.exit(4) }
	if startup_bytes[0] != 7 || startup_bytes[127] != 9 { C.exit(5) }
}
')
	}
}

fn test_native_module_globals_and_initializers_follow_dependencies() {
	$if linux && amd64 {
		result := native_runtime_fixture_result('module_globals', [
			'module main
import parent
import child
fn C.exit(int)
struct LocalChild { shared int }
__global shared = 100
fn init() { shared += 1 }
fn main() {
	if shared != 101 { C.exit(1) }
	if parent.value() != 15 { C.exit(2) }
	if child.value() != 5 { C.exit(3) }
	child := LocalChild{shared: 72}
	if child.shared != 72 { C.exit(4) }
}
',
			'module parent
import child
__global shared = child.value()
fn init() { shared += 10 }
pub fn value() int { return shared }
',
			'module child
__global shared = 2
fn init() { shared += 3 }
pub fn value() int { return shared }
',
		])
		assert result.exit_code == 0, result.output
	}
}

fn test_native_builtin_initialization_precedes_module_globals_and_init() {
	$if linux && amd64 {
		result := native_runtime_fixture_result('builtin_startup', [
			'module main
import dependent
fn C.exit(int)
__global main_phase = startup_phase()
fn init() { main_phase += dependent.value() }
fn main() {
	if main_phase != 31 { C.exit(1) }
	if dependent.value() != 22 { C.exit(2) }
}
',
			'module dependent
__global dependent_phase = startup_phase()
fn init() { dependent_phase += 13 }
pub fn value() int { return dependent_phase }
',
			'module builtin
__global native_startup_phase = 4
fn builtin_init() { native_startup_phase += 5 }
pub fn startup_phase() int { return native_startup_phase }
',
		])
		assert result.exit_code == 0, result.output
	}
}

fn test_native_literal_pointer_store_preserves_adjacent_canary() {
	$if linux && amd64 {
		mut m := ssa.Module.new()
		i8_type := m.type_store.get_int(8)
		i32_type := m.type_store.get_int(32)
		i64_type := m.type_store.get_int(64)
		ptr_type := m.type_store.get_ptr(i8_type)
		pair_type := m.type_store.get_tuple([ptr_type, i64_type])
		global := m.add_global('literal_and_canary', pair_type)
		main_id := m.new_function('main', i32_type)
		entry := m.add_block(main_id, 'entry')
		zero := m.get_or_add_const(i64_type, '0')
		eight := m.get_or_add_const(i64_type, '8')
		canary := m.get_or_add_const(i64_type, '123456789')
		canary_ptr := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(i64_type),
			[global, eight])
		m.add_instr(.store, entry, ssa.TypeID(0), [canary, canary_ptr])
		literal := m.add_value(.string_literal, ptr_type, '%.*f', 0)
		literal_ptr := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(ptr_type),
			[global, zero])
		m.add_instr(.store, entry, ssa.TypeID(0), [literal, literal_ptr])
		value := m.add_instr(.load, entry, i64_type, [canary_ptr])
		changed := m.add_instr(.ne, entry, i32_type, [value, canary])
		m.add_instr(.ret, entry, ssa.TypeID(0), [changed])
		output := os.join_path(os.vtmp_dir(), 'amd64_literal_canary_${os.getpid()}')
		defer {
			os.rm(output) or {}
		}
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		result := os.exec([output])
		assert result.exit_code == 0, result.output
	}
}

fn test_native_stdio_globals_use_the_libc_stream() {
	$if linux && amd64 {
		result := native_runtime_fixture_result('stdio', ['module main
struct C.FILE {}
__global C.stderr &C.FILE
fn C.fputs(voidptr, &C.FILE) i32
fn C.fflush(&C.FILE) i32
fn main() {
	message := "native stdio marker"
	C.fputs(message.str, C.stderr)
	C.fflush(C.stderr)
}
'])
		assert result.exit_code == 0, result.output
		assert result.output.contains('native stdio marker')
	}
}

fn run_native_runtime_fixture(name string, source string) {
	result := native_runtime_fixture_result(name, [source])
	assert result.exit_code == 0, '${name}: ${result.output}'
}

fn native_runtime_fixture_result(name string, sources []string) os.Result {
	mut paths := []string{}
	for i, source in sources {
		path := os.join_path(os.vtmp_dir(), 'amd64_runtime_${name}_${os.getpid()}_${i}.v')
		os.write_file(path, source) or { panic(err) }
		paths << path
	}
	output := paths[0].all_before_last('.')
	defer {
		for path in paths {
			os.rm(path) or {}
		}
		os.rm(output) or {}
	}
	build_native_runtime_fixture(paths, output, false)
	return os.exec([output])
}

fn build_native_runtime_fixture(paths []string, output string, detach_send bool) {
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_files(paths)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	if detach_send {
		// Only the send probe uses a detached spawn.
		mut detached_count := 0
		for i, node in a.nodes {
			if node.kind == .spawn_expr {
				call := a.node(a.child(&node, 0))
				callee := a.node(a.child(call, 0))
				if callee.value == 'send' {
					a.nodes[i].flags |= flat.node_flag_detached_spawn
					detached_count++
				}
			}
		}
		assert detached_count == 1
	}
	m := ssa.build_with_used(a, map[string]bool{}, tc)
	mut g := Gen.new(m)
	g.gen()
	g.write_and_link(output)
}

fn test_native_system_runtime_fixtures() {
	$if linux && amd64 {
		dir := os.join_path(os.vtmp_dir(), 'amd64_system_runtime_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		output := os.join_path(dir, 'program')
		// Finish the fork-based checks before any threads are started.
		shared_cases := ['filelock', 'process_capture', 'payload_pointer', 'string_ordering',
			'backtrace', 'map_get_and_set', 'map_equality', 'external_double_underscore', 'uname',
			'aggregate', 'callback']
		isolated_cases := {
			'detached':  0
			'alternate': 77
			'preserve':  78
			'panic':     1
		}
		marker := 'native runtime passed '
		base := native_runtime_source('native_runtime.vv').all_before('\nfn main() {')
		mut source := base + '\n'
		// Keep the shared ARM64 fixtures intact and use one copy of each declaration.
		for name in ['native_threads.vv', 'native_signal.vv'] {
			mut fragment := native_runtime_source(name).all_before('\nfn main() {').all_after('module main\n')
			for declaration in ['fn C.exit(int)', 'fn C.alarm(u32) u32', 'fn C.close(i32) i32',
				'__global g_main_argc = int(0)', '__global g_main_argv = unsafe { nil }',
				'fn arguments() []string { return []string{} }'] {
				fragment = fragment.replace_once(declaration + '\n', '')
			}
			source += fragment + '\n'
		}
		source += native_runtime_source('amd64_runtime_cases.vv')
		source += '
fn main() {
	args := arguments()
	if args.len == 1 { check_arguments() return }
	if args.len != 2 { C.exit(100) }
'
		source += '\tif args[1] == "shared" {\n'
		for name in shared_cases {
			// Write the marker without buffering so it survives a later failure.
			line := marker + name
			length := line.len + 1
			source += '\t\tcheck_${name}()\n'
			source += '\t\tif C.write(1, c"${line}\\n", ${length}) != ${length} { C.exit(102) }\n'
		}
		source += '\t\treturn\n\t}\n'
		for name in isolated_cases.keys() {
			source += '\tif args[1] == "${name}" { check_${name}() return }\n'
		}
		source += '\tC.exit(101)\n}\n'
		os.write_file(path, source)!
		build_native_runtime_fixture([path], output, true)
		arguments_result := os.exec([output])
		assert arguments_result.exit_code == 0, arguments_result.output
		shared_result := os.exec([output, 'shared'])
		assert shared_result.exit_code == 0, shared_result.output
		completed := shared_result.output.split_into_lines().filter(it.starts_with(marker)).map(it.all_after(marker))
		assert completed == shared_cases, shared_result.output
		for name, expected in isolated_cases {
			result := os.exec([output, name])
			assert result.exit_code == expected, 'fixture ${name}: ${result.exit_code}: ${result.output}'
			if name == 'panic' {
				assert result.output.contains('native panic message')
			}
		}
	}
}

fn test_native_exit_stdio_and_platform_fixtures() {
	$if linux && amd64 {
		dir := os.join_path(os.vtmp_dir(), 'amd64_exit_stdio_platform_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		output := os.join_path(dir, 'program')
		data_file := os.join_path(dir, 'data')
		permissions_file := os.join_path(dir, 'permissions')
		source := native_runtime_source('amd64_exit_stdio_platform.vv').replace_once('NATIVE_TEST_DATA_FILE',
			data_file).replace_once('NATIVE_TEST_PERMISSIONS_FILE', permissions_file)
		os.write_file(path, source)!
		build_native_runtime_fixture([path], output, false)
		for name, expected in {
			'return': 0
			'exit':   7
		} {
			result := os.exec([output, name])
			assert result.exit_code == expected, result.output
			assert result.output.trim_space() == 'body\nfirst\nsecond\nfirst', result.output
		}
		stdio := os.exec([output, 'c_string_stdio'])
		assert stdio.exit_code == 0, stdio.output
		assert stdio.output == 'fixed\none 7\nptr 9\n', stdio.output

		platform := os.exec([output, 'platform'])
		assert platform.exit_code == 0, platform.output
		permissions := os.stat(permissions_file)!
		assert permissions.mode & 0o777 == 0o600
		os.write_file(permissions_file, 'permissions')!
		assert os.read_file(permissions_file)! == 'permissions'
	}
}

fn native_runtime_source(name string) string {
	return os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata', name)) or {
		panic(err)
	}
}
