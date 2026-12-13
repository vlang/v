module main

import os
import v.cmdexec

fn fastc_review_fixture(name string) string {
	root := os.join_path(os.vtmp_dir(), 'fastc_review_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'fastc_review' }") or {
		panic(err)
	}
	return root
}

fn fastc_review_run(root string, flags []string) string {
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', ...flags,
		'-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

fn test_fastc_local_capturing_closures_release_runtime_slots() {
	$if !macos && !linux {
		return
	}
	root := fastc_review_fixture('closures')
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), r'module main
import builtin.closure as _

type Callback = fn () int

fn local_return(value int) int {
	callback := fn [value] () int { return value }
	defer { assert callback() == value }
	return callback()
}

fn escaping(value int) Callback {
	callback := fn [value] () int { return value }
	alias := callback
	return alias
}

struct Holder {
	callback Callback
}

fn stored(value int) Holder {
	callback := fn [value] () int { return value }
	return Holder{callback: callback}
}

fn main() {
	baseline := g_closure.live.len
	for i in 0 .. 2048 {
		callback := fn [i] () int { return i }
		other := fn [i] () int { return i + 1 }
		assert callback() == i
		assert other() == i + 1
		assert g_closure.live.len == baseline + 2
		defer { assert callback() == i }
	}
	assert g_closure.live.len == baseline
	for i in 0 .. 16 {
		callback := fn [i] () int { return i }
		assert callback() == i
		if i < 8 { continue }
		break
	}
	assert g_closure.live.len == baseline
	assert local_return(73) == 73
	assert g_closure.live.len == baseline
	{
		value := 42
		callback := fn [value] () int { return value }
		assert "${callback()}" == "42"
	}
	assert g_closure.live.len == baseline
	{
		value := 42
		_ := fn [value] () int { return value }
	}
	assert g_closure.live.len == baseline
	callback := escaping(42)
	holder := stored(73)
	assert callback() == 42
	assert holder.callback() == 73
	assert g_closure.live.len == baseline + 2
	println("released")
}
') or { panic(err) }
	assert fastc_review_run(root, ['-nocache']) == 'released'
}

fn test_fastc_blank_import_retains_native_registration() {
	$if !macos && !linux {
		return
	}
	root := fastc_review_fixture('registration')
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'registration')) or { panic(err) }
	os.write_file(os.join_path(root, 'registration', 'registration.v'), r'module registration
#flag @VMODROOT/registration.c
fn C.unused_registration_function() int
pub struct Marker {}
') or { panic(err) }
	os.write_file(os.join_path(root, 'registration.c'), 'extern int registered;
__attribute__((constructor)) static void register_native(void) { registered = 73; }
int unused_registration_function(void) { return 0; }
') or { panic(err) }
	os.write_file(os.join_path(root, 'reader.c'), 'int registered;
int read_registration(void) { return registered; }
') or { panic(err) }
	os.write_file(os.join_path(root, 'reader.h'), 'int read_registration(void);\n') or {
		panic(err)
	}
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, r'module main
import registration as _
#flag @VMODROOT/reader.c
#include "@VMODROOT/reader.h"
fn C.read_registration() int
fn main() { println(C.read_registration()) }
') or { panic(err) }
	assert fastc_review_run(root, ['-nocache']) == '73'
	// A type-only import cannot prove a binary artifact has no side effects.
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	object := os.join_path(root, 'registration.o')
	compile := cmdexec.run(tcc, ['-c', '-o', object, os.join_path(root, 'registration.c')])
	assert compile.exit_code == 0, compile.output
	os.write_file(os.join_path(root, 'registration', 'registration.v'), r'module registration
#flag @VMODROOT/registration.o
fn C.unused_registration_function() int
pub struct Marker {}
') or { panic(err) }
	os.write_file(main_path, r'module main
import registration
#flag @VMODROOT/reader.c
#include "@VMODROOT/reader.h"
fn C.read_registration() int
fn main() {
	_ := registration.Marker{}
	println(C.read_registration())
}
') or { panic(err) }
	assert fastc_review_run(root, ['-nocache']) == '73'
}

fn test_fastc_cached_links_notice_replaced_native_artifacts() {
	$if !macos && !linux {
		return
	}
	root := fastc_review_fixture('native_cache')
	defer {
		os.rmdir_all(root) or {}
	}
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	source := os.join_path(root, 'native.c')
	object := os.join_path(root, 'native.o')
	archive := os.join_path(root, 'native.a')
	os.write_file(os.join_path(root, 'native.h'), 'int native_answer(void);\n') or {
		panic(err)
	}
	for artifact in ['native.o', 'native.a'] {
		os.write_file(os.join_path(root, 'main.v'), 'module main
#flag @VMODROOT/${artifact}
#include "@VMODROOT/native.h"
fn C.native_answer() int
fn main() { println(C.native_answer()) }
') or { panic(err) }
		for answer in [41, 73] {
			os.write_file(source, 'int native_answer(void) { return ${answer}; }\n') or {
				panic(err)
			}
			compile := cmdexec.run(tcc, ['-c', '-o', object, source])
			assert compile.exit_code == 0, compile.output
			if artifact.ends_with('.a') {
				pack := cmdexec.run(tcc, ['-ar', 'rcs', archive, object])
				assert pack.exit_code == 0, pack.output
			}
			// Keep V source and native path unchanged, with caching enabled.
			assert fastc_review_run(root, []) == answer.str()
		}
	}
}

fn comptime_branch_value_expression(branch int, body string, fallback string) string {
	return match branch {
		0 { '\$if true {\n${body}\n} \$else { ${fallback} }' }
		1 { '\$if false { ${fallback} } \$else {\n${body}\n}' }
		else { '\$if false { ${fallback} } \$else \$if true {\n${body}\n} \$else { ${fallback} }' }
	}
}

fn test_comptime_expression_branches_preserve_values_and_cleanup() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_branch_value_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	template := r'module main
struct Value { number int }
struct Observation { mut: value int }
fn add_one(value int) int { return value + 1 }
fn fallible(ok bool) !int {
    if !ok { return error("failed") }
    return 42
}
fn load(ok bool) bool {
    value := STRUCT_BRANCH
    return value.number == 42
}
fn saved_value_with_cleanup(mut observed Observation) int {
    saved := CLEANUP_BRANCH
    return saved
}
fn main() {
    assert load(true)
    assert !load(false)
    optional := OPTION_BRANCH
    if value := optional {
        assert value.number == 42
    } else {
        panic("lost the branch-local option payload")
    }
    nested_number := NUMBER_BRANCH
    assert nested_number == 42
    nested_call := CALL_BRANCH
    assert nested_call == 42
    old_increment := INCREMENT_BRANCH
    assert old_increment == 41
    old_decrement := DECREMENT_BRANCH
    assert old_decrement == 43
    following_value := POSTFIX_STATEMENT_BRANCH
    assert following_value == 42
    $if check_fastc_cleanup ? {
        mut cleanup_observed := Observation{}
        assert saved_value_with_cleanup(mut cleanup_observed) == 42
        assert cleanup_observed.value == 42
    }
}
'
	mut imports := []string{}
	mut checks := []string{}
	for branch in 0 .. 3 {
		mut source := template.replace('STRUCT_BRANCH', comptime_branch_value_expression(branch,
			r'number := fallible(ok) or { return false }
Value{number: number}', 'Value{}'))
		source = source.replace('OPTION_BRANCH', comptime_branch_value_expression(branch,
			r'wrapped := ?Value(Value{number: 42})
wrapped', '?Value(none)'))
		source = source.replace('NUMBER_BRANCH', comptime_branch_value_expression(branch,
			r'number := 41
$if true { number + 1 } $else { 0 }', '0'))
		source = source.replace('CALL_BRANCH', comptime_branch_value_expression(branch,
			r'number := 41
$if false { 0 } $else $if true { add_one(number) } $else { 0 }', '0'))
		source = source.replace('INCREMENT_BRANCH', comptime_branch_value_expression(branch,
			r'mut number := 41
number++', '0'))
		source = source.replace('DECREMENT_BRANCH', comptime_branch_value_expression(branch,
			r'mut number := 43
number--', '0'))
		source = source.replace('POSTFIX_STATEMENT_BRANCH', comptime_branch_value_expression(branch,
			r'mut number := 41
number++
number', '0'))
		source = source.replace('CLEANUP_BRANCH', comptime_branch_value_expression(branch,
			r'mut number := 41
$if true { number++ }
defer { observed.value = number; number = 0 }
number', '0'))
		name := 'branch_value_${branch}'
		dir := os.join_path(root, name)
		os.mkdir_all(dir)!
		module := source.replace_once('module main', 'module ${name}').replace_once('fn main() {', 'pub fn exercise() {')
		os.write_file(os.join_path(dir, 'case.v'), module)!
		imports << 'import ${name}'
		checks << '\t${name}.exercise()'
	}
	selected_dir := os.join_path(root, 'selected_branch')
	os.mkdir_all(selected_dir)!
	selected := $embed_file('testdata/oracle_selected_branch.vv').to_string().replace_once('module main', 'module selected_branch').replace_once('fn main()', 'pub fn exercise()')
	os.write_file(os.join_path(selected_dir, 'case.v'), selected)!
	for backend in ['c', 'fastc'] {
		// The ordinary backend shares the original selected-branch reference with these variants.
		entry_imports := imports.join('\n') + if backend == 'c' {
			'\nimport selected_branch'
		} else {
			''
		}
		entry_checks := checks.join('\n') + if backend == 'c' {
			'\n\tselected_branch.exercise()'
		} else {
			''
		}
		os.write_file(os.join_path(root, 'main.v'), 'module main\n${entry_imports}\nfn main() {\n${entry_checks}\n}\n')!
		program := os.join_path(root, 'program_${backend}')
		mut args := ['-b', backend, '-gc', 'none', '-nocache', '-o', program]
		if backend == 'fastc' {
			// FastC supports TCC and Clang, not an inherited GCC from VFLAGS.
			// The C backend omits this compile-time branch defer.
			args << ['-cc', 'clang', '-d', 'check_fastc_cleanup']
		}
		args << root
		build := cmdexec.run(@VEXE, args)
		assert build.exit_code == 0, '${backend}: ${build.output}'
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, '${backend}: ${run.output}'
		if backend == 'c' {
			assert run.output == 'selected branch\n', run.output
		}
	}
}

fn test_fastc_generic_atomic_operations_preserve_width_and_pointer_slots() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_generic_atomics_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	// These are real host atomic operations with the same raw-bit contract as
	// Vinix's width-specific CAS assembly entry points.
	os.write_file(os.join_path(root, 'atomic_host.h'), r'#include <stdint.h>
static uint8_t vinix_cas8(void *address, uint8_t expected, uint8_t desired) {
    __atomic_compare_exchange_n((uint8_t *)address, &expected, desired, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);
    return expected;
}
static uint32_t vinix_cas32(void *address, uint32_t expected, uint32_t desired) {
    __atomic_compare_exchange_n((uint32_t *)address, &expected, desired, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);
    return expected;
}
static uint64_t vinix_cas64(void *address, uint64_t expected, uint64_t desired) {
    __atomic_compare_exchange_n((uint64_t *)address, &expected, desired, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);
    return expected;
}
static uint32_t vinix_ldset32(void *address, uint32_t bits) {
    return __atomic_fetch_or((uint32_t *)address, bits, __ATOMIC_SEQ_CST);
}
static uint64_t vinix_ldset64(void *address, uint64_t bits) {
    return __atomic_fetch_or((uint64_t *)address, bits, __ATOMIC_SEQ_CST);
}
') or { panic(err) }
	os.write_file(os.join_path(root, 'main.c.v'), r'module main
#include "atomic_host.h"
fn C.vinix_cas8(voidptr, u8, u8) u8
fn C.vinix_cas32(voidptr, u32, u32) u32
fn C.vinix_cas64(voidptr, u64, u64) u64
fn C.vinix_ldset32(voidptr, u32) u32
fn C.vinix_ldset64(voidptr, u64) u64

type Counter = u32

struct Thread { value u64; guard u64 }
struct State {
mut:
	flag bool
	byte u8 = 99
	number u32
	integer int
	pending_signals u64
	slot &Thread = unsafe { nil }
	guard u64 = 0x123456789abcdef0
}

// Keep the kernel width selection and bit-copying. On x86 use the
// Vinix cmpxchg constraints; ARM uses the equivalent host atomics.
fn cas[T](mut here T, _ifthis T, writethis T) bool {
	if sizeof(T) == 1 {
		mut expected := u8(0)
		mut desired := u8(0)
		unsafe { C.memcpy(&expected, &_ifthis, 1); C.memcpy(&desired, &writethis, 1) }
		$if amd64 {
			mut ret := false
			mut target := unsafe { &u8(here) }
			asm volatile amd64 {
				lock cmpxchg target, desired
				; +a (expected)
				  +m (*target) as target
				  =@ccz (ret)
				; r (desired)
				; memory
			}
			return ret
		} $else { return C.vinix_cas8(voidptr(here), expected, desired) == expected }
	}
	if sizeof(T) == 4 {
		mut expected := u32(0)
		mut desired := u32(0)
		unsafe { C.memcpy(&expected, &_ifthis, 4); C.memcpy(&desired, &writethis, 4) }
		$if amd64 {
			mut ret := false
			mut target := unsafe { &u32(here) }
			asm volatile amd64 {
				lock cmpxchg target, desired
				; +a (expected)
				  +m (*target) as target
				  =@ccz (ret)
				; r (desired)
				; memory
			}
			return ret
		} $else { return C.vinix_cas32(voidptr(here), expected, desired) == expected }
	}
	if sizeof(T) == 8 {
		mut expected := u64(0)
		mut desired := u64(0)
		unsafe { C.memcpy(&expected, &_ifthis, 8); C.memcpy(&desired, &writethis, 8) }
		$if amd64 {
			mut ret := false
			mut target := unsafe { &u64(here) }
			asm volatile amd64 {
				lock cmpxchg target, desired
				; +a (expected)
				  +m (*target) as target
				  =@ccz (ret)
				; r (desired)
				; memory
			}
			return ret
		} $else { return C.vinix_cas64(voidptr(here), expected, desired) == expected }
	}
	panic("unsupported atomic width")
}

fn selected_width[T](value T) int {
	$if T is bool { return 1 }
	$else $if T is u32 || T is i32 { return 4 }
	$else $if T is u64 || T is i64 || T is uint || T is int { return 8 }
	$else { return sizeof(T) }
}

fn bts[T](mut var T, bit u8) bool {
	$if amd64 {
		mut ret := false
		unsafe {
			asm volatile amd64 {
				lock bts var, bit
				; +m (*var) as var
				  =@ccc (ret)
				; r (u16(bit)) as bit
				; memory
			}
		}
		return ret
	} $else {
		mask := unsafe { T(1) << bit }
		$if T is u32 || T is i32 || T is int {
			old := C.vinix_ldset32(voidptr(var), u32(mask))
			return old & u32(mask) != 0
		} $else $if T is u64 || T is i64 || T is uint || T is int || T is voidptr {
			old := C.vinix_ldset64(voidptr(var), u64(mask))
			return old & u64(mask) != 0
		} $else { $compile_error("unsupported bit-set width") }
		return false
	}
}

fn optional_reference(value &u64) ?&u64 { return value }

fn pointer_depth[T](value T) int {
	$if T is &Thread { return 1 }
	$else $if T is &&Thread { return 2 }
	$else { return 0 }
}

fn forwarded_cas[T](mut slot T, expected T, desired T) bool {
	return cas(mut slot, expected, desired)
}

fn identity[T](value T) T { return value }

fn forwarded_identity[T](mut value T) T { return identity(value) }

fn read[T](value &T) T { return *value }

fn forwarded_read[T](mut value T) T { return read(&value) }

fn read_pointer_value[T](mut value T) u64 {
	copied := read(value)
	assert sizeof(copied) == sizeof(Thread)
	return copied.value
}

fn append_values(mut values []string, remaining int) {
	if remaining == 0 { return }
	values << "item"
	append_values(mut values, remaining - 1)
}

fn fill_values(mut values map[string]string, remaining int) {
	if remaining == 0 { return }
	values["item"] = "filled"
	fill_values(mut values, remaining - 1)
}

fn values_len(values []string) int { return values.len }

fn append_and_read(mut values []string) int {
	append_values(mut values, 3)
	return values_len(values)
}

fn main() {
	mut state := State{}
	assert cas[bool](mut &state.flag, false, true)
	assert state.flag
	assert state.byte == 99
	assert cas[u32](mut &state.number, u32(0), u32(513))
	assert state.number == 513
	wide := int(1) << 40
	assert cas[int](mut &state.integer, 0, wide)
	assert state.integer == wide
	first := &Thread{value: 17}
	second := &Thread{value: 18}
	assert cas[&Thread](mut &state.slot, unsafe { nil }, first)
	assert uint(state.slot) == uint(first)
	assert !cas(mut &state.slot, unsafe { nil }, second)
	assert uint(state.slot) == uint(first)
	assert cas(mut &state.slot, first, second)
	assert uint(state.slot) == uint(second)
	assert state.guard == 0x123456789abcdef0
	mut pointer := first
	// Explicit T selects pointer-slot mutation; an inferred bare mut pointer
	// refers to its pointee under the ordinary V generic inference rules.
	assert cas[&Thread](mut pointer, first, second)
	assert uint(pointer) == uint(second)
	assert forwarded_cas[&Thread](mut pointer, second, first)
	assert uint(pointer) == uint(first)
	mut other := second
	mut slot := &pointer
	assert cas[&&Thread](mut &slot, &pointer, &other)
	assert uint(slot) == uint(&other)
	assert uint(identity(second)) == uint(second)
	assert uint(forwarded_identity[&Thread](mut pointer)) == uint(pointer)
	copied_thread := forwarded_identity(mut pointer)
	assert sizeof(copied_thread) == sizeof(Thread)
	assert copied_thread.value == 17
	assert copied_thread.guard == 0
	assert forwarded_identity[int](mut state.integer) == wide
	assert uint(forwarded_read[&Thread](mut pointer)) == uint(pointer)
	assert forwarded_read[int](mut state.integer) == wide
	assert read_pointer_value[&Thread](mut pointer) == 17
	assert first.value == 17
	assert second.value == 18
	mut counter := Counter(3)
	assert cas[Counter](mut &counter, Counter(3), Counter(5))
	assert counter == Counter(5)
	mut bits := u64(0)
	mut entry := optional_reference(&bits) or { panic("missing entry") }
	assert !bts(mut entry, u8(10))
	assert bits == u64(1) << 10
	assert bts(mut entry, u8(10))
	mut copied_entry := entry
	assert !bts(mut copied_entry, u8(55))
	assert bits == (u64(1) << 10) | (u64(1) << 55)
	assert uint(entry) == uint(&bits)
	assert uint(copied_entry) == uint(&bits)
	assert !bts(mut &state.pending_signals, u8(55))
	assert state.pending_signals == u64(1) << 55
	assert bts(mut &state.pending_signals, u8(55))
	assert state.guard == 0x123456789abcdef0
	mut number_entry := &state.number
	assert !bts(mut number_entry, u8(20))
	assert state.number == 513 | (u32(1) << 20)
	assert selected_width(false) == 1
	assert selected_width(u32(1)) == 4
	assert selected_width(wide) == 8
	assert selected_width(counter) == 4
	assert selected_width(&counter) == sizeof(voidptr)
	assert selected_width(second) == sizeof(voidptr)
	assert pointer_depth(second) == 1
	assert pointer_depth(&second) == 2
	mut values := []string{}
	assert append_and_read(mut values) == 3
	assert values.len == 3
	assert values[2] == "item"
	mut mapped := map[string]string{}
	fill_values(mut mapped, 3)
	assert mapped["item"] == "filled"
	println("atomic generics work")
}
') or { panic(err) }
	vroot := os.real_path(os.join_path(@DIR, '../../../..'))
	for arch in ['amd64', 'arm64'] {
		c_path := os.join_path(root, 'atomic_${arch}.c')
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache',
			'-target-libc-headers', '-os', 'vinix', '-arch', arch, '-gc', 'none', '-manualfree',
			'-nofloat', '-d', 'no_backtrace', '-exclude', '@vlib/builtin/backtraces_nix.c.v', '-o',
			c_path, root], vroot, {
			'VEXE':    @VEXE
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert build.exit_code == 0, '${arch}: ${build.output}'
		mut flags := ['-w', '-O2', '-fno-strict-aliasing', '-D__vinix__']
		$if macos {
			flags << ['-target',
				if arch == 'amd64' { 'x86_64-apple-darwin' } else { 'arm64-apple-darwin' }]
		}
		mut can_run := false
		$if amd64 {
			can_run = arch == 'amd64'
		}
		$if arm64 {
			can_run = arch == 'arm64'
		}
		$if macos && arm64 {
			if arch == 'amd64' {
				can_run = cmdexec.run('arch', ['-x86_64', '/usr/bin/true']).exit_code == 0
			}
		}
		if !can_run {
			$if !macos {
				continue
			}
			object := os.join_path(root, '${arch}.o')
			flags << ['-c', c_path, '-o', object]
			compiled := cmdexec.run('clang', flags)
			assert compiled.exit_code == 0, '${arch}: ${compiled.output}'
			continue
		}
		program := os.join_path(root, 'atomic_${arch}')
		flags << [c_path, '-o', program]
		compiled := cmdexec.run('clang', flags)
		assert compiled.exit_code == 0, '${arch}: ${compiled.output}'
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, '${arch}: ${run.output}'
		assert run.output.trim_space() == 'atomic generics work', run.output
	}
}
