import os

fn test_unrelated_zero_argument_result_keeps_local_storage_on_the_stack() {
	root := os.join_path(os.vtmp_dir(), 'unrelated_scalar_result_' + os.getpid().str())
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	header_path := os.join_path(root, 'borrow.h')
	os.write_file(header_path, '#include <stdint.h>\nstatic void borrow(int32_t *p) { *p = 0; }\n') or {
		panic(err)
	}
	source := 'module main

#include "HEADER_PATH"

fn C.borrow(&i32)

$if aligned_owner ? {
	@[aligned: 64]
	struct Owner {
	mut:
		value i32
	}
} $else {
	struct Owner {
	mut:
		value i32
	}
}

fn (mut o Owner) destroy() {
	C.borrow(&o.value)
}

$if wide_result ? {
	fn read() !u64 {
		return 7
	}
} $else {
	fn read() !u8 {
		return 7
	}
}

fn check_read() {
	value := read() or { panic(err) }
	assert value == 7
}

fn main() {
	mut o := Owner{value: 1}
	o.destroy()
	assert o.value == 0
	$if control ? {
		check_read()
	} $else {
		assert read()! == 7
	}
}
'.replace('HEADER_PATH', header_path.replace('\\', '/'))
	source_path := os.join_path(root, 'main.c.v')
	os.write_file(source_path, source) or { panic(err) }
	for mode in ['default', 'control', 'aligned_owner', 'wide_result'] {
		mut args := [@VEXE, '-nocache', '-gc', 'none']
		if mode != 'default' {
			args << ['-d', mode]
		}
		c_path := os.join_path(root, mode + '.c')
		generated := os.exec([...args, '-o', c_path, source_path])
		assert generated.exit_code == 0, generated.output
		c_code := os.read_file(c_path) or { panic(err) }
		assert c_code.contains('main__Owner o = '), mode + ': local was moved to the heap'
		assert c_code.contains('Owner__destroy(&o)'), mode + ': local storage was not borrowed'
		exe_path := os.join_path(root, mode + if os.user_os() == 'windows' { '.exe' } else { '' })
		compiled := os.exec([...args, '-o', exe_path, source_path])
		assert compiled.exit_code == 0, compiled.output
		ran := os.exec([exe_path])
		assert ran.exit_code == 0, ran.output
	}
}

fn test_zero_argument_result_preserves_aliases_retained_in_globals() {
	root := os.join_path(os.vtmp_dir(), 'scalar_result_global_' + os.getpid().str())
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := 'module main

struct Owner {
	value i32
}

struct RetainedError {
	owner &Owner
}

fn (e RetainedError) msg() string {
	return "retained"
}

fn (e RetainedError) code() int {
	return 1
}

__global retained &Owner = unsafe { nil }

fn keep(value &Owner) {
	retained = value
}

fn read_retained() !u8 {
	return RetainedError{owner: retained}
}

fn retain_then_read() !u8 {
	retained_on_heap := Owner{value: 42}
	keep(&retained_on_heap)
	return read_retained()!
}

fn main() {
	value := retain_then_read() or {
		assert err is RetainedError
		if err is RetainedError {
			assert err.owner.value == 42
		}
		u8(7)
	}
	assert value == 7
	assert retained.value == 42
}
'
	// A retained argument must stay alive even when the later Result is a
	// literal-only reader and carries no alias through its own return value.
	for mode in ['error', 'literal'] {
		case_source := if mode == 'literal' {
			source.replace('return RetainedError{owner: retained}', 'return 7')
		} else {
			source
		}
		source_path := os.join_path(root, mode + '.v')
		os.write_file(source_path, case_source) or { panic(err) }
		args := [@VEXE, '-nocache', '-gc', 'none', '-enable-globals']
		c_path := os.join_path(root, mode + '.c')
		generated := os.exec([...args, '-o', c_path, source_path])
		assert generated.exit_code == 0, generated.output
		c_code := os.read_file(c_path) or { panic(err) }
		assert c_code.contains('main__Owner* retained_on_heap = '), mode + ': retained alias outlives its stack frame'
		exe_path := os.join_path(root, mode + if os.user_os() == 'windows' { '.exe' } else { '' })
		compiled := os.exec([...args, '-o', exe_path, source_path])
		assert compiled.exit_code == 0, compiled.output
		ran := os.exec([exe_path])
		assert ran.exit_code == 0, ran.output
	}
}
