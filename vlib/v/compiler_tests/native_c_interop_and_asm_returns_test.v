import os
import v.cmdexec
import v.tempname

fn test_c_signature_types_can_be_used_as_native_casts() {
	root := os.join_path(os.vtmp_dir(), 'c_signature_typedef_cast_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'native.h'), '#include <stdint.h>
typedef uint32_t DeviceId;
typedef uint16_t AudioFormat;
typedef uint32_t ReturnOnly;
typedef uint32_t Wide;
typedef uint16_t Narrow;
typedef enum { blend_alpha = 1, blend_add = 2 } BlendMode;
typedef struct { uint32_t value; } NativeGUID;
typedef NativeGUID DeviceGUID;
static uint32_t take_device(DeviceId value) { return value; }
static uint16_t take_format(AudioFormat value) { return value; }
static ReturnOnly make_device(void) { return 29; }
static Wide make_wide(void) { return 65543; }
static uint16_t take_narrow(Narrow value) { return value; }
static uint32_t take_blend(BlendMode value) { return value; }
static NativeGUID make_guid(void) { NativeGUID guid = { 11 }; return guid; }
static uint32_t take_guid(DeviceGUID guid) { return guid.value; }
static uint32_t ordinary_call(uint32_t value) { return value + 1; }
')!
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '#flag -I @DIR
#include "native.h"
type DeviceID = u32
enum Blend {
	alpha = 1
	add = 2
}
fn C.take_device(value C.DeviceId) u32
fn main() {
	device := C.DeviceId(DeviceID(7))
	assert C.take_device(device) == 7
	assert C.take_format(C.AudioFormat(u16(0x8010))) == 0x8010
	assert u32(C.ReturnOnly(23)) == 23
	assert u32(C.make_device()) == 29
	assert u32(C.Narrow(C.make_wide())) == 7
	assert C.take_narrow(C.Narrow(C.make_wide())) == 7
	assert C.take_blend(C.BlendMode(Blend.add)) == 2
	assert C.take_guid(C.DeviceGUID(C.make_guid())) == 11
	assert C.ordinary_call(41) == 42
}
fn C.take_format(value C.AudioFormat) u16
fn C.make_device() C.ReturnOnly
fn C.make_wide() C.Wide
fn C.take_narrow(value C.Narrow) u16
fn C.take_blend(value C.BlendMode) u32
fn C.make_guid() C.NativeGUID
fn C.take_guid(value C.DeviceGUID) u32
fn C.ordinary_call(value u32) u32
')!
	args := [@VEXE, '-no-retry-compilation', '-cc', @CCOMPILER]
	normal_job := spawn os.exec([...args, 'run', source])
	windows_c_path := os.join_path(root, 'windows.c')
	windows_job := spawn os.exec([@VEXE, '-no-retry-compilation', '-os', 'windows', '-cc', 'msvc',
		'-gc', 'none', '-o', windows_c_path, source])
	binary := os.join_path(root, 'native_casts')
	serial := os.exec([...args, '-no-parallel', '-nocache', '-b', 'c', '-o', binary, 'run', source])
	normal := normal_job.wait()
	windows_generated := windows_job.wait()
	assert normal.exit_code == 0, normal.output
	assert serial.exit_code == 0, serial.output
	c_source := os.read_file(binary + '.c')!
	start := c_source.index('((DeviceGUID[1]){') or { panic(c_source) }
	end := c_source[start..].index('})[0]') or { panic(c_source) }
	native_expr := c_source[start..start + end + '})[0]'.len]
	assert native_expr == '((DeviceGUID[1]){make_guid()})[0]', native_expr
	assert !c_source.contains('(DeviceGUID)(make_guid())'), c_source
	// Compile the emitted native expression as strict C, without the V runtime's
	// unrelated compiler extensions. This catches casts to aggregate typedefs.
	if os.file_name(@CCOMPILER) in ['gcc', 'clang', 'cc'] {
		strict_source := os.join_path(root, 'strict.c')
		strict_exe := os.join_path(root, 'strict')
		os.write_file(strict_source, '#include "native.h"\nint main(void) { return take_guid(${native_expr}) != 11; }\n')!
		strict_compile := os.exec([@CCOMPILER, '-std=c11', '-pedantic-errors', '-o', strict_exe,
			strict_source])
		assert strict_compile.exit_code == 0, strict_compile.output
		strict_run := os.exec([strict_exe])
		assert strict_run.exit_code == 0, strict_run.output
	}
	assert windows_generated.exit_code == 0, windows_generated.output
	windows_c := os.read_file(windows_c_path)!
	assert windows_c.contains(native_expr), windows_c
	assert !windows_c.contains('(DeviceGUID)(make_guid())'), windows_c
}

fn test_undeclared_c_calls_are_not_mistaken_for_typedef_casts() {
	root := os.join_path(os.vtmp_dir(), 'c_signature_unknown_call_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, 'fn C.take_device(value C.DeviceId) u32
fn main() {
	C.MissingType(u32(7))
}
')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-check', source])
	assert result.exit_code != 0, result.output
	assert result.output.contains('unknown C function: `C.MissingType`'), result.output
}

fn test_explicit_callback_casts_keep_the_named_function_conversion() {
	root := os.join_path(os.vtmp_dir(), 'explicit_callback_cast_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, '0_globals.v'), '@[translated]
module main

@[markused]
@[weak] __global states = [State{callback: Callback{generic: Erased(voidptr(update_object))}},
	State{callback: Callback{generic: Erased(voidptr(update_pair))}}]!

fn main() {
	mut object := Object{value: 7}
	delta := Delta{value: 19}
	// A direct, typed callback still uses the original function.
	direct := Direct{callback: update_object}
	direct.callback(&object)
	assert object.value == 18
	assert voidptr(direct.callback) == voidptr(update_object)

	// Keep explicit conversions in a standalone value and local union field.
	standalone := Erased(voidptr(update_object))
	assert voidptr(standalone) == voidptr(update_object)
	ObjectCallback(voidptr(standalone))(&object)
	assert object.value == 29
	local := Callback{generic: Erased(voidptr(update_pair))}
	assert voidptr(local.generic) == voidptr(update_pair)
	local.pair(&object, &delta)
	assert object.value == 48

	// Translated C tables store generic pointers and call through typed members.
	assert voidptr(states[0].callback.generic) == voidptr(update_object)
	assert voidptr(states[1].callback.generic) == voidptr(update_pair)
	states[0].callback.object(&object)
	states[1].callback.pair(&object, &delta)
	assert object.value == 78
}
')!
	os.write_file(os.join_path(root, 'a_types.v'), '@[translated]
module main

type Action = fn ()
type ObjectCallback = fn (&Object)
union Callback {
	generic Action
	object ObjectCallback
	pair fn (&Object, &Delta)
}
struct Object {
mut:
	value i32
}
struct Delta {
	value i32
}
struct State {
	callback Callback
}
struct Direct {
	callback ObjectCallback
}
')!
	os.write_file(os.join_path(root, 'z_callbacks.v'), '@[translated]
module main

type Erased = fn ()

fn update_object(object &Object) {
	object.value += 11
}

fn update_pair(object &Object, delta &Delta) {
	object.value += delta.value
}
')!
	args := [@VEXE, '-no-retry-compilation', '-translated', '-gc', 'none', '-cc', @CCOMPILER]
	normal_job := spawn os.exec([...args, 'run', root])
	binary := os.join_path(root, 'callbacks')
	serial := os.exec([...args, '-no-parallel', '-nocache', '-b', 'c', '-o', binary, 'run', root])
	normal := normal_job.wait()
	assert normal.exit_code == 0, normal.output
	assert serial.exit_code == 0, serial.output
	c_path := binary + '.c'
	c_source := os.read_file(c_path)!
	// GCC and TCC can accept the incompatible initializer as a warning. Check
	// that both global and local generic fields retain an actual conversion.
	assert !c_source.contains('.generic = update_object')
	assert !c_source.contains('.generic = update_pair')
	assert !c_source.contains('standalone = update_object')
	assert c_source.contains('.callback = update_object')
	if os.file_name(@CCOMPILER) in ['cc', 'gcc', 'clang'] {
		// Check the complete emitted C without translated-mode warning flags.
		mut strict_flags := []string{}
		if os.file_name(@CCOMPILER) == 'clang' {
			strict_flags << '-Werror=incompatible-function-pointer-types'
		} else if os.file_name(@CCOMPILER) == 'gcc' {
			strict_flags << '-Werror=incompatible-pointer-types'
		}
		checked := os.exec([@CCOMPILER, '-std=gnu11', ...strict_flags, '-fsyntax-only', c_path])
		assert checked.exit_code == 0, checked.output
	}
}

fn test_native_callback_info_alias_preserves_by_value_c_types() {
	root := os.join_path(os.vtmp_dir(), 'c_struct_callback_info_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'native'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'native_callback_info' }\n")!
	os.write_file(os.join_path(root, 'native', 'native.h'), '#include <stddef.h>
#include <stdint.h>

typedef struct {
	const char* data;
	size_t length;
} NativeStringView;
typedef void (*NativeCallback)(int, NativeStringView, void*, void*);
typedef struct {
	const void* nextInChain;
	NativeCallback callback;
	void* userdata1;
	void* userdata2;
} NativeCallbackInfo;
typedef struct { uint64_t id; } NativeFuture;

static NativeFuture native_request(NativeCallbackInfo info) {
	NativeStringView message = {"ready", 5};
	NativeFuture future = {42};
	info.callback(1, message, info.userdata1, info.userdata2);
	return future;
}
')!
	os.write_file(os.join_path(root, 'native', 'native.c.v'), 'module native

#include "@DIR/native.h"

@[typedef]
struct C.NativeStringView {
pub:
	data &char
	length uint
}

pub type StringView = C.NativeStringView
pub type Callback = fn (i32, StringView, voidptr, voidptr)

@[typedef]
struct C.NativeCallbackInfo {
pub:
	nextInChain voidptr
	callback Callback = unsafe { nil }
	userdata1 voidptr
	userdata2 voidptr
}

pub type CallbackInfo = C.NativeCallbackInfo

@[typedef]
struct C.NativeFuture {
pub:
	id u64
}

pub type Future = C.NativeFuture

fn C.native_request(info C.NativeCallbackInfo) C.NativeFuture

pub fn request(info CallbackInfo) Future {
	return C.native_request(info)
}
')!
	os.write_file(os.join_path(root, 'main.v'), 'import native

struct State {
mut:
	calls int
}

fn on_ready(status i32, message native.StringView, userdata1 voidptr, userdata2 voidptr) {
	assert status == 1
	assert message.length == 5
	assert unsafe { message.data.vstring_with_len(int(message.length)) } == "ready"
	// The C API returns the pointer to the V-owned callback state.
	mut state := unsafe { &State(userdata1) }
	state.calls++
	assert userdata2 == userdata1
}

fn main() {
	mut state := State{}
	info := native.CallbackInfo{
		nextInChain: unsafe { nil }
		callback: on_ready
		userdata1: &state
		userdata2: &state
	}
	assert native.request(info).id == 42
	assert native.request(native.CallbackInfo{callback: on_ready, userdata1: &state,
		userdata2: &state}).id == 42
	assert state.calls == 2
}
')!
	modes := [[]string{}, ['-no-parallel', '-nocache']]
	mut jobs := []thread os.Result{}
	for i, flags in modes {
		output := os.join_path(root, 'callback_${i}')
		jobs << spawn cmdexec.run_in_merged_with_env(@VEXE, ['-no-retry-compilation', '-gc', 'none',
			'-cc', @CCOMPILER, ...flags, '-o', output, 'run', root], '', {
			'VFLAGS': ''
		})
	}
	results := jobs.wait()
	for i, result in results {
		assert result.exit_code == 0, '${modes[i]}: ${result.output}'
	}
}

fn test_header_owned_c_structs_and_repeated_includes() {
	root := os.join_path(os.vtmp_dir(), 'v_header_owned_and_repeated_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }

	os.write_file(os.join_path(root, 'types.h'), '#ifndef V3_HEADER_OWNED_TYPES_H
#define V3_HEADER_OWNED_TYPES_H
typedef struct V3HeaderOwnedImpl_ {
	long long value;
} V3HeaderOwnedAlias;
typedef struct {
	long long value;
} _V3HeaderOwnedAlias;
typedef struct V3HeaderOwnedTag {
	long long value;
} V3HeaderOwnedTag;
#endif
')!
	os.write_file(os.join_path(root, 'wrapper.h'), '#include "types.h"\n')!
	os.write_file(os.join_path(root, 'library.h'), '#ifndef V3_SINGLE_HEADER_DECLARATION
#define V3_SINGLE_HEADER_DECLARATION
int v_single_header_value(void);
#endif

#ifdef V3_SINGLE_HEADER_IMPLEMENTATION
int v_single_header_value(void) {
	return 42;
}
#endif
')!
	os.write_file(os.join_path(root, 'main.v'), 'module main

#flag -I @DIR
#include "wrapper.h"
#include "library.h"
#define V3_SINGLE_HEADER_IMPLEMENTATION
#include "library.h"

@[typedef]
struct C.V3HeaderOwnedAlias {
	value int
}

@[typedef]
struct C._V3HeaderOwnedAlias {
	value int
}

struct C.V3HeaderOwnedTag {
	value int
}

fn C.v_single_header_value() int

fn main() {
	alias := C.V3HeaderOwnedAlias{
		value: 20
	}
	private_alias := C._V3HeaderOwnedAlias{
		value: 20
	}
	tag := C.V3HeaderOwnedTag{
		value: 2
	}
	println(alias.value + private_alias.value + tag.value)
	println(C.v_single_header_value())
}
')!
	out := os.join_path(root, 'out')
	compile := os.exec([@VEXE, '--no-parallel', os.join_path(root, 'main.v'), '-b', 'c', '-o',
		'${out}'])
	assert compile.exit_code == 0, compile.output
	run := os.exec([out])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '42\n42', run.output
	generated := os.read_file(out + '.c')!
	assert !generated.contains('typedef struct V3HeaderOwnedAlias V3HeaderOwnedAlias;'), generated
	assert !generated.contains('struct V3HeaderOwnedAlias {'), generated
	assert !generated.contains('struct _V3HeaderOwnedAlias'), generated
	assert !generated.contains('struct V3HeaderOwnedTag {'), generated

	// library.h sits beside main.v, and the generated C is compiled elsewhere,
	// so the include names the header by its resolved path.
	header := os.real_path(os.join_path(root, 'library.h')).replace('\\', '/')
	include := '#include "${header}"'
	assert generated.count(include) == 2, generated
	first_include := generated.index(include) or { -1 }
	define := generated.index('#define V3_SINGLE_HEADER_IMPLEMENTATION') or { -1 }
	assert first_include >= 0, generated
	assert define > first_include, generated
	assert generated[define..].contains(include), generated
}

fn test_macos_header_only_objective_c_uses_objective_c_translation_unit() {
	$if macos {
		root := os.join_path(os.vtmp_dir(), 'v_header_only_objective_c_${tempname.unique_token()}')
		os.mkdir(root)!
		defer { os.rmdir_all(root) or {} }
		os.write_file(os.join_path(root, 'objective_c_api.h'), '#ifndef __OBJC__
#error this header requires an Objective-C translation unit
#endif
@interface V3HeaderOnlyObject
@end
')!
		os.write_file(os.join_path(root, 'main.v'), 'module main

#flag -I @DIR
#include "objective_c_api.h"

fn main() {
	println(42)
}
')!
		out := os.join_path(root, 'out')
		compile := os.exec([@VEXE, '-nocache', '--no-parallel', '-cc', 'clang',
			os.join_path(root, 'main.v'), '-b', 'c', '-o', '${out}'])
		assert compile.exit_code == 0, compile.output
		run := os.exec([out])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '42', run.output
	}
}

fn test_naked_assembly_owns_integer_pointer_and_stack_argument_returns() ! {
	$if !amd64 || !(linux || macos) {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'naked_asm_returns_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixture := os.join_path(@VEXEROOT, 'vlib/v/compiler_tests/testdata/naked_asm_returns/main.v')
	for prod in [false, true] {
		program := os.join_path(root, 'native_${prod}')
		mut command := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-cc', clang]
		if prod { command << '-prod' }
		command << ['-o', program, fixture]
		built := os.exec(command)
		assert built.exit_code == 0, built.output
		ran := os.exec([program])
		assert ran.exit_code == 0 && ran.output.trim_space() == 'naked ABI returns passed', ran.output
	}
}

fn test_ordinary_functions_still_require_a_v_return_and_naked_returns_are_type_checked() ! {
	root := os.join_path(os.vtmp_dir(), 'naked_asm_diagnostics_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := {
		'ordinary':   'fn work() int {}
fn main() { println(work()) }
'
		'wrong_type': '@[_naked]
fn work() int { return "wrong" }
fn main() { println(work()) }
'
	}
	for name, source in cases {
		os.write_file(os.join_path(root, '${name}.v'), source)!
	}
	names := cases.keys()
	mut jobs := []thread os.Result{}
	for name in names {
		path := os.join_path(root, '${name}.v')
		jobs << spawn os.exec([@VEXE, '-check', path])
	}
	results := jobs.wait()
	for i, checked in results {
		name := names[i]
		assert checked.exit_code != 0, checked.output
		if name == 'ordinary' {
			assert checked.output.contains('missing return at end of function `work`'), checked.output
		} else {
			assert checked.output.contains('return') && checked.output.contains('string'), checked.output
		}
	}
}

fn test_c_extern_called_from_imported_const_has_prototype() {
	root := os.join_path(os.vtmp_dir(), 'v_c_extern_const_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'hidden')) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'hidden', 'hidden.c.v'), 'module hidden\n\n#flag -lhidden\nfn C.hidden_external() int\n\npub const hidden_value = helper() + C.hidden_external()\n\nfn helper() int {\n\treturn 7\n}\n') or {
		panic(err)
	}
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, 'module main\n\nimport hidden\n\nfn main() {\n\tprintln(hidden.hidden_value)\n}\n') or {
		panic(err)
	}
	out_path := os.join_path(root, 'out.c')
	result := os.exec([@VEXE, '-gc', 'none', '-nocache', '-o', out_path, main_path])
	assert result.exit_code == 0, result.output
	c_code := os.read_file(out_path) or { panic(err) }
	assert c_code.contains('int hidden_external(void);'), 'missing C prototype for const initializer'
	assert c_code.contains('hidden__hidden_value = hidden__helper() + hidden_external();')
}

fn test_imported_modules_retain_marked_native_declarations() ! {
	root := os.join_path(os.vtmp_dir(), 'module_extern_markused_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'bindings'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'bindings', 'bindings.c.v'), 'module bindings
@[markused; c_extern]
fn C.kept_native_symbol() int
pub fn anchor() int { return 7 }
')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import bindings\nfn main() { assert bindings.anchor() == 7 }\n')!
	uncached_output := os.join_path(root, 'uncached.c')
	output := os.join_path(root, 'main.c')
	args := [@VEXE, '-b', 'c', '-gc', 'none']
	uncached_job := spawn os.exec([...args, '-nocache', '-o', uncached_output, source])
	cached_args := [...args, '-o', output, source]
	first := os.exec(cached_args)
	uncached := uncached_job.wait()
	check_kept_native_symbol(uncached, uncached_output)!
	check_kept_native_symbol(first, output)!
	check_kept_native_symbol(os.exec(cached_args), output)!
}

fn check_kept_native_symbol(result os.Result, output string) ! {
	assert result.exit_code == 0, result.output
	assert os.read_file(output)!.split_into_lines().any(it.ends_with(' kept_native_symbol(void);'))
}

fn test_c23_boolean_keywords_compile_and_run() {
	$if !linux && !macos {
		return
	}
	test_dir := os.join_path(os.vtmp_dir(), 'compiler_c23_boolean_${os.getpid()}')
	os.mkdir_all(test_dir)!
	defer {
		os.rmdir_all(test_dir) or {}
	}
	probe := os.join_path(test_dir, 'keywords.c')
	// Some compilers accept a C23 draft flag without implementing its keywords.
	os.write_file(probe, 'int main(void) { bool value = true; return value == false; }\n')!
	source := os.join_path(test_dir, 'main.v')
	os.write_file(source, 'fn negate(value bool) bool {
	return !value
}

fn main() {
	values := [true, false, true]
	mut flipped := []bool{}
	for value in values {
		flipped << negate(value)
	}
	assert flipped == [false, true, false]
	println(negate(true))
	println(negate(false))
	println(flipped)
}
')!
	mut jobs := []thread os.Result{}
	mut binaries := []string{}
	mut labels := []string{}
	for name in ['gcc', 'clang'] {
		compiler := os.find_abs_path_of_executable(name) or { continue }
		mut dialect := ''
		for candidate in ['-std=gnu23', '-std=gnu2x'] {
			available := cmdexec.run(compiler, [candidate, '-fsyntax-only', probe])
			if available.exit_code == 0 {
				dialect = candidate
				break
			}
		}
		if dialect.len == 0 {
			continue
		}
		version := cmdexec.run(compiler, ['--version'])
		flags := if version.output.contains('clang') {
			'${dialect} -Werror=keyword-macro'
		} else {
			dialect
		}
		binary := os.join_path(test_dir, name)
		binaries << binary
		labels << '${name} ${dialect}'
		jobs << spawn cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-cstrict', '-cc', compiler,
			'-cflags', flags, '-o', binary, source])
	}
	results := jobs.wait()
	for i, compiled in results {
		assert compiled.exit_code == 0, '${labels[i]}: ${compiled.output}'
		executed := cmdexec.run(binaries[i], [])
		assert executed.exit_code == 0, executed.output
		assert executed.output == 'false\ntrue\n[false, true, false]\n', executed.output
	}
}

fn test_manual_crt_declarations_compile_after_c23_string_macros() {
	$if !linux && !macos {
		return
	}
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_c23_string_macros_${os.getpid()}')
	os.mkdir_all(test_dir)!
	defer {
		os.rmdir_all(test_dir) or {}
	}
	header := os.join_path(test_dir, 'string_macros.h')
	// Reproduce the C23 function-like _Generic spelling even on older libc.
	// Parenthesized names inside each macro still refer to the libc functions.
	os.write_file(header, '#include <string.h>
#undef memchr
#undef strchr
#undef strrchr
#undef strstr
#define memchr(s, c, n) _Generic((s), default: (memchr))((s), (c), (n))
#define strchr(s, c) _Generic((s), default: (strchr))((s), (c))
#define strrchr(s, c) _Generic((s), default: (strrchr))((s), (c))
#define strstr(s, n) _Generic((s), default: (strstr))((s), (n))
static inline int v_c23_string_macros_work(void) {
    char text[] = "hello";
    return memchr(text, \'l\', 5) == text + 2 &&
        strchr(text, \'l\') == text + 2 &&
        strrchr(text, \'l\') == text + 3 &&
        strstr(text, "ell") == text + 1;
}
')!
	v_file := os.join_path(test_dir, 'main.c.v')
	// A preinclude places the macros before the manual CRT declarations, matching
	// the glibc 2.43 build failure in https://github.com/vlang/v/issues/28384.
	os.write_file(v_file, '#preinclude "${header.replace('\\', '/')}"
fn C.v_c23_string_macros_work() int
fn main() {
	assert C.v_c23_string_macros_work() == 1
}
')!
	mut jobs := []thread os.Result{}
	mut compilers := []string{}
	mut files := []string{}
	for name in ['gcc', 'clang'] {
		compiler := os.find_abs_path_of_executable(name) or { continue }
		c_file := os.join_path(test_dir, '${name}.c')
		compilers << compiler
		files << c_file
		jobs << spawn cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-cc', compiler, '-o', c_file,
			v_file])
	}
	results := jobs.wait()
	for i, generated in results {
		assert generated.exit_code == 0, generated.output
		compiled := cmdexec.run(compilers[i], ['-std=gnu11', '-fsyntax-only', files[i]])
		assert compiled.exit_code == 0, '${compilers[i]}: ${compiled.output}'
	}
}

fn test_public_naked_accepts_an_assembly_return() ! {
	root := os.join_path(os.vtmp_dir(), 'public_naked_return_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixture := os.join_path(@VEXEROOT, 'vlib/v/compiler_tests/testdata/naked_asm_returns/main.v')
	source := os.read_file(fixture)!.replace('@[_naked]', '@[naked]')
	path := os.join_path(root, 'main.v')
	os.write_file(path, source)!
	checked := os.exec([@VEXE, '-arch', 'amd64', '-check', path])
	assert checked.exit_code == 0, checked.output
}
