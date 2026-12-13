import os
import v.cmdexec
import v.tempname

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
	for flags in [[]string{}, ['-no-parallel', '-nocache']] {
		result := cmdexec.run_in_merged_with_env(@VEXE, ['-no-retry-compilation', '-gc', 'none',
			'-cc', @CCOMPILER, ...flags, 'run', root], '', {
			'VFLAGS': ''
		})
		assert result.exit_code == 0, '${flags}: ${result.output}'
	}
}

fn test_header_owned_c_structs_and_repeated_includes() {
	root := os.join_path(os.vtmp_dir(), 'v3_header_owned_and_repeated_${tempname.unique_token()}')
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
int v3_single_header_value(void);
#endif

#ifdef V3_SINGLE_HEADER_IMPLEMENTATION
int v3_single_header_value(void) {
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

fn C.v3_single_header_value() int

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
	println(C.v3_single_header_value())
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
		root := os.join_path(os.vtmp_dir(), 'v3_header_only_objective_c_${tempname.unique_token()}')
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
