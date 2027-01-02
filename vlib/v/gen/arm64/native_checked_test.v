// vtest build: macos && arm64
module main

import os
import v.util.vtest.native_fixture

struct CheckedAllocCase {
	name      string
	body      string
	expected  string
	exit_code int
}

// None of these programs includes a C header of its own, so they are linked by the
// built-in Mach-O linker, which has no C support object.
const checked_alloc_cases = [
	CheckedAllocCase{
		name:     'roundtrip'
		body:     'p := unsafe { malloc(16) }\nmut q := unsafe { v_realloc(p, 4096) }\nunsafe { q[4095] = 7 }\nprintln(unsafe { q[4095] })\nunsafe { free(q) }'
		expected: '7'
	},
	CheckedAllocCase{
		name:      'double_free'
		body:      'p := unsafe { malloc(16) }\nunsafe { free(p) }\nunsafe { free(p) }'
		expected:  'double free or use after free'
		exit_code: 1
	},
	CheckedAllocCase{
		name:      'realloc_freed'
		body:      'p := unsafe { malloc(16) }\nunsafe { free(p) }\nunsafe { v_realloc(p, 32) }'
		expected:  'realloc of a freed pointer'
		exit_code: 1
	},
	CheckedAllocCase{
		name:      'stack_free'
		body:      'x := 42\nunsafe { free(&x) }'
		expected:  'free of a pointer that was not allocated by V'
		exit_code: 1
	},
	CheckedAllocCase{
		// The buffers of `getcwd` and `getline` belong to libc's heap.
		name:     'libc_buffers'
		body:     'println(os.getwd().len > 0)\nprintln(os.get_line())'
		expected: 'true\npiped line'
	},
	CheckedAllocCase{
		name:     'explicit_libc_heap'
		body:     'unsafe {\n\tC.free(C.malloc(16))\n\tC.free(C.realloc(C.calloc(1, 4), 64))\n\trelease := FnRelease(C.free)\n\trelease(C.malloc(8))\n}\nprintln("released")'
		expected: 'released'
	},
	CheckedAllocCase{
		// Map storage comes from aligned allocations of the native runtime.
		name:     'map_storage'
		body:     'mut m := map[string]int{}\nfor i in 0 .. 500 {\n\tm[i.str()] = i\n}\nfor i in 0 .. 250 {\n\tm.delete(i.str())\n}\nmut c := m.clone()\nprintln(m.len + c["300"])\nunsafe {\n\tm.free()\n\tc.free()\n}'
		expected: '550'
	},
	CheckedAllocCase{
		name:     'threads'
		body:     'mut threads := []thread int{}\nfor _ in 0 .. 8 {\n\tthreads << spawn allocate_many(2000)\n}\nprintln(threads.wait())'
		expected: '[2000, 2000, 2000, 2000, 2000, 2000, 2000, 2000]'
	},
]

fn test_arm64_checked_unsafe_allocator() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_checked_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		compiler := os.join_path(root, 'compiler')
		source := os.join_path(root, 'checked.v')
		binary := os.join_path(root, 'checked')
		input := os.join_path(root, 'input.txt')
		os.write_file(input, 'piped line\n')!
		for c in checked_alloc_cases {
			import_line := if c.body.contains('os.') { 'import os\n\n' } else { '' }
			os.write_file(source, import_line + 'type FnRelease = fn (voidptr)

fn allocate_many(count int) int {
	mut values := []string{}
	for i in 0 .. count {
		values << i.str() + "x"
	}
	return values.len
}

fn main() {\n${c.body}\n}\n')!
			args := [@VEXE, '-gc', 'none', '-nocache', '-checked-unsafe', '-b', 'arm64', '-o',
				binary, source]
			compiled := native_fixture.run('arm64', @VEXE, compiler, args)
			assert compiled.exit_code == 0, '${c.name}: ${compiled.output}'
			// The warning about missing checks is only for builds without the checked allocator.
			assert !compiled.output.contains('-checked-unsafe'), '${c.name}: ${compiled.output}'
			result := os.exec(['/bin/sh', '-c', r'"$1" < "$2"', 'sh', binary, input])
			assert result.exit_code == c.exit_code, '${c.name}: ${result.output}'
			assert result.output.contains(c.expected), '${c.name}: ${result.output}'
		}
	}
}

fn test_arm64_checked_unsafe_prealloc_keeps_the_arena() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_checked_prealloc_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'prealloc.v')
		binary := os.join_path(root, 'prealloc')
		os.write_file(source, 'fn main() {\n\tmut m := map[int]string{}\n\tfor i in 0 .. 100 {\n\t\tm[i] = i.str()\n\t}\n\tprintln(m[42])\n}\n')!
		args := [@VEXE, '-prealloc', '-nocache', '-checked-unsafe', '-b', 'arm64', '-o', binary,
			source]
		compiled := native_fixture.run('arm64', @VEXE, os.join_path(root, 'compiler'), args)
		assert compiled.exit_code == 0, compiled.output
		assert compiled.output.contains('index bounds checks only'), compiled.output
		result := os.exec([binary])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '42'
	}
}
