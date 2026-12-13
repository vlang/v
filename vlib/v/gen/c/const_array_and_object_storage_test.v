module main

import os
import strings
import v.cmdexec

// The transform lowers `for name in names` to `names[i]` and appends that index
// node after the declarations it generated last: here the closure lifted from
// `helper.run`, whose markers put the module `helper` in front of it. The const
// reference must still resolve in main.v, where it was written, and that must
// not depend on how many threads scan the AST.
fn test_const_array_iterated_after_generated_module_decls_gets_fixed_storage() {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_const_fixed_storage_ctx_${os.getpid()}')
	helper_dir := os.join_path(test_dir, 'helper')
	os.mkdir_all(helper_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	os.write_file(os.join_path(test_dir, 'v.mod'), "Module { name: 'const_fixed_storage_ctx' }") or {
		panic(err)
	}
	os.write_file(os.join_path(helper_dir, 'helper.v'), 'module helper

pub fn run() int {
	f := fn (x int) int {
		return x + 1
	}
	return f(1)
}
') or { panic(err) }
	// Enough lowered bodies after the closure that a scan thread starts inside them.
	fn_count := 120
	mut source := strings.new_builder(40_000)
	source.writeln("module main\n\nimport helper\n\nconst names = ['a', 'bb', 'ccc']\n")
	for i in 0 .. fn_count {
		source.writeln('fn count_${i}(k int) string {
	mut n := ${i}
	for name in names {
		n += name.len * k
	}
	s := "v\${n} \${k} \${n + k} \${n * 2} \${k - 1}"
	return s + "\${s.len}" + "\${n}x\${k}"
}
')
	}
	source.writeln('fn main() {\n\tprintln(helper.run())\n\tmut total := 0')
	for i in 0 .. fn_count {
		source.writeln('\ttotal += count_${i}(${i}).len')
	}
	source.writeln('\tprintln(total)\n}')
	v_file := os.join_path(test_dir, 'main.v')
	os.write_file(v_file, source.str()) or { panic(err) }
	for jobs in ['1', '2', '8'] {
		binary := os.join_path(test_dir, 'main_${jobs}')
		c_file := '${binary}.c'
		// The executable build retains C for the eight-worker storage check.
		mut args := ['-nocache']
		if jobs == '8' {
			$if linux {
				if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc',
					'sanitize-memory-clang'] {
					args << ['-gc', 'none']
					$if glibc ? {
						args << '-glibc'
					}
				}
			}
			args << ['-b', 'c', '-o', binary, 'run', v_file]
		} else {
			args << ['-o', c_file, v_file]
		}
		built := cmdexec.run_in_merged_with_env(@VEXE, args, test_dir, {
			'VJOBS': jobs
		})
		assert built.exit_code == 0, 'VJOBS=${jobs}: ${built.output}'
		if jobs == '8' {
			assert built.output.trim_space().split_into_lines() == ['2', '3139'], built.output
		}
		code := os.read_file(c_file) or { panic(err) }
		assert code.contains('const string main__names[3] = '), 'VJOBS=${jobs}: `names` lost its fixed storage'
		assert !code.contains('Array main__names;'), 'VJOBS=${jobs}'
		assert code.contains('main__names[v_fixed_index('), 'VJOBS=${jobs}'
	}
}

// Bulk operations share a const reference between their lowered `.data` and
// `.len` selectors. The length use must not hide the array header that data needs.
fn test_const_array_bulk_operations_keep_dynamic_storage() {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_const_array_header_storage_${os.getpid()}')
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	v_file := os.join_path(test_dir, 'main.v')
	os.write_file(v_file, 'module main

const append_names = ["append_a", "append_b"]
const prepend_names = ["prepend_a", "prepend_b"]
const insert_names = ["insert_a", "insert_b"]
const index_only_names = ["fixed_a", "fixed_b"]

fn main() {
	assert append_names[0] == "append_a"
	mut appended := ["before"]
	appended << append_names
	assert appended == ["before", "append_a", "append_b"]

	assert prepend_names[0] == "prepend_a"
	mut prepended := ["after"]
	prepended.prepend(prepend_names)
	assert prepended == ["prepend_a", "prepend_b", "after"]

	assert insert_names[0] == "insert_a"
	mut inserted := ["before", "after"]
	inserted.insert(1, insert_names)
	assert inserted == ["before", "insert_a", "insert_b", "after"]

	assert index_only_names[0] == "fixed_a"
	assert index_only_names.len == 2
}
') or { panic(err) }
	for jobs in ['1', '8'] {
		binary := os.join_path(test_dir, 'main_${jobs}')
		c_file := '${binary}.c'
		mut args := ['-nocache', '-gc', 'none']
		if jobs == '8' {
			$if linux && glibc ? {
				if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
					args << '-glibc'
				}
			}
			// Selecting the backend retains the C used by the executable build.
			args << ['-b', 'c', '-o', binary, 'run', v_file]
		} else {
			args << ['-o', c_file, v_file]
		}
		built := cmdexec.run_in_merged_with_env(@VEXE, args, test_dir, {
			'VJOBS': jobs
		})
		assert built.exit_code == 0, 'VJOBS=${jobs}: ${built.output}'
		code := os.read_file(c_file) or { panic(err) }
		for name in ['append_names', 'prepend_names', 'insert_names'] {
			assert code.contains('Array main__${name};'), 'VJOBS=${jobs}: `${name}` lost its array header'
			assert !code.contains('const string main__${name}[2]'), 'VJOBS=${jobs}: `${name}` has fixed storage'
		}
		assert code.contains('const string main__index_only_names[2] = '), 'VJOBS=${jobs}: index-only const lost its fixed storage'
	}
}

fn test_profiled_darwin_objects_keep_native_clock_linkage() {
	$if !linux && !macos {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'object_profile_clock_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'clock.v')
	output := os.join_path(root, 'clock.c')
	// Profiling must supply its native timer dependencies without an explicit
	// time import. Generate Darwin C on Linux and macOS hosts that have Clang.
	os.write_file(source, "@[export: 'clock_value']\nfn clock_value() int { return 42 }\n")!
	generated := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os', 'macos',
		'-is_o', '-profile', os.join_path(root, 'profile'), '-o', output, source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(output)!
	// Preserve the emitted native declarations and linkage scopes. Compile this
	// slice against separate native definitions so no Darwin SDK is needed.
	mut declarations := []string{}
	for line in code.split_into_lines() {
		is_clock := (line.starts_with('u64 ') || line.starts_with('i32 ')
			|| line.starts_with('extern ')) && line.ends_with(';')
			&& (line.contains('mach_absolute_time(') || line.contains('mach_timebase_info('))
		if is_clock || line.starts_with('#pragma clang attribute') {
			if line == '#pragma clang attribute pop' {
				declarations << 'u64 read_clock(void) { mach_timebase_info_data_t info; mach_timebase_info(&info); return mach_absolute_time() * info.numer / info.denom; }'
			}
			declarations << line
		}
	}
	selected := declarations.join('\n')
	assert selected.contains('mach_absolute_time(void);'), selected
	assert selected.contains('mach_timebase_info(mach_timebase_info_data_t*);'), selected
	assert selected.contains('#pragma clang attribute push'), selected
	assert selected.contains('#pragma clang attribute pop'), selected
	types := 'typedef unsigned long long u64;\ntypedef int i32;\ntypedef struct { unsigned int numer, denom; } mach_timebase_info_data_t;\n'
	probe := os.join_path(root, 'probe.c')
	os.write_file(probe, types + selected + '\nint main(void) { return read_clock() == 42 ? 0 : 1; }\n')!
	native := os.join_path(root, 'native.c')
	os.write_file(native, types + 'u64 mach_absolute_time(void) { return 21; }\nint mach_timebase_info(mach_timebase_info_data_t* info) { info->numer = 2; info->denom = 1; return 0; }\n')!
	executable := os.join_path(root, 'probe')
	compiled := os.exec([cc, '-std=c99', '-Werror', '-o', executable, probe, native])
	assert compiled.exit_code == 0, compiled.output
	ran := os.exec([executable])
	assert ran.exit_code == 0, ran.output
}

fn test_clang_objects_keep_static_locals_and_private_storage_separate() {
	$if !linux && !macos {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'object_static_locals_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	host_source := os.join_path(root, 'host.c')
	os.write_file(host_source, 'extern int first_public, second_public;
extern int first_next(void), second_next(void);
int main(void) {
    if (first_public != 7 || second_public != 7) return 1;
    first_public = 19;
    second_public = 23;
    if (first_next() != 208) return 2;
    if (first_next() != 211) return 3;
    if (second_next() != 212) return 4;
    if (first_next() != 214) return 5;
    if (second_next() != 215) return 6;
    return 0;
}
')!
	host_object := os.join_path(root, 'host.o')
	compiled_host := os.exec([cc, '-c', host_source, '-o', host_object])
	assert compiled_host.exit_code == 0, compiled_host.output
	mut all_objects := []string{cap: 4}
	for profile in [false, true] {
		dir := os.join_path(root, 'profile_${profile}')
		os.mkdir_all(dir)!
		mut objects := []string{}
		for name in ['first', 'second'] {
			source := os.join_path(dir, '${name}.v')
			os.write_file(source, "@[translated]
module main

__global private_bias = i32(3)

@[export: '${name}_public']
__global exported_value = i32(7)

const private_message = 'four'
const private_values = [i32(7), i32(11)]!
const private_runtime = seed()

fn seed() i32 {
	return 31
}

fn bump() i32 {
	mut static state := i32(10)
	state++
	return state
}

fn other_bump() i32 {
	mut static state := i32(100)
	state++
	return state
}

fn lazy_bump() i32 {
	mut static state := [i32(31)]
	state[0]++
	return state[0]
}

@[export: '${name}_next']
fn next() i32 {
	return bump() + other_bump() + lazy_bump() + private_bias + exported_value +
		i32(private_message.len) + private_values[0] + private_runtime
}
")!
			object := os.join_path(dir, '${name}.o')
			mut args := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-cc', cc,
				'-o', object]
			if profile {
				args << ['-profile', os.join_path(dir, '${name}.profile')]
			}
			args << source
			compiled := os.exec(args)
			assert compiled.exit_code == 0, compiled.output
			objects << object
		}
		executable := os.join_path(dir, 'host')
		linked := os.exec([cc, '-o', executable, host_object, objects[0], objects[1], '-lm', '-lpthread'])
		assert linked.exit_code == 0, 'profile=${profile}: ${linked.output}'
		run := os.exec([executable])
		assert run.exit_code == 0, 'profile=${profile}: ${run.output}'
		all_objects << objects
	}
	symbols := os.exec(['nm', '-g', ...all_objects])
	assert symbols.exit_code == 0, symbols.output
	for line in symbols.output.split_into_lines() {
		fields := line.fields()
		if fields.len == 0 {
			continue
		}
		symbol := fields.last().trim_left('_')
		assert symbol !in ['private_bias', 'private_message', 'private_values', 'private_runtime',
			'seed', 'bump', 'other_bump', 'lazy_bump', 'next'], symbols.output
	}
}

fn test_clang_autofree_objects_declare_drop_helpers_with_object_linkage() {
	$if !linux && !macos {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'object_drop_helpers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'entries.v')
	os.write_file(source, "module main

struct Entry {
	name string
	tags []string
}

@[export: 'entry_total']
fn entry_total() int {
	mut entries := [Entry{
		name: 'first'.clone()
		tags: ['a'.clone(), 'b'.clone()]
	}]
	entries << Entry{
		name: 'second'.clone()
	}
	mut total := 0
	for entry in entries {
		total += entry.name.len + entry.tags.len
	}
	return total
}
")!
	base_args := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-autofree', '-is_o']
	// The type block forward-declares autofree's element drop helper and the IError
	// sentinels before the object's helper and storage definitions. Clang rejects a
	// definition whose internal_linkage is missing from the first declaration.
	object := os.join_path(root, 'entries.o')
	compiled := os.exec([...base_args, '-cc', cc, '-o', object, source])
	assert compiled.exit_code == 0, compiled.output
	host_source := os.join_path(root, 'host.c')
	os.write_file(host_source, 'extern int entry_total(void);
int main(void) { return entry_total() == 13 ? 0 : 1; }
')!
	executable := os.join_path(root, 'host')
	linked := os.exec([cc, '-o', executable, host_source, object, '-lm', '-lpthread'])
	assert linked.exit_code == 0, linked.output
	ran := os.exec([executable])
	assert ran.exit_code == 0, ran.output
	// Keep the program on the forward-declared helper path, inside the linkage scope.
	c_output := os.join_path(root, 'entries.c')
	generated := os.exec([...base_args, '-o', c_output, source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(c_output)!
	prototype := 'static void __v3_ownership_drop_Entry(main__Entry* _value);'
	helpers := code.split_into_lines().filter(it.starts_with('static void __v3_ownership_drop_'))
	assert code.contains(prototype), helpers.str()
	scope := code.all_before(prototype).all_after_last('#pragma clang attribute ')
	assert scope.starts_with('push('), scope.all_before('\n')
}
