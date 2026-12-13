import os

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
	normal := os.exec([...args, 'run', source])
	assert normal.exit_code == 0, normal.output

	binary := os.join_path(root, 'native_casts')
	serial := os.exec([...args, '-no-parallel', '-nocache', '-b', 'c', '-o', binary, 'run', source])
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
	windows_c_path := os.join_path(root, 'windows.c')
	windows_generated := os.exec([@VEXE, '-no-retry-compilation', '-os', 'windows', '-cc', 'msvc',
		'-gc', 'none', '-o', windows_c_path, source])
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
	normal := os.exec([...args, 'run', root])
	assert normal.exit_code == 0, normal.output

	binary := os.join_path(root, 'callbacks')
	serial := os.exec([...args, '-no-parallel', '-nocache', '-b', 'c', '-o', binary, 'run', root])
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
