module main

import os
import v.cmdexec

// Nested FastC builds select their own C compiler; a GCC choice inherited from the
// outer runner's VFLAGS (sanitizer and musl jobs) is not a FastC compiler.
fn testsuite_begin() {
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
}

struct FastcNilCase {
	name   string
	source string
	c_file bool
}

fn test_fastc_nil_uses_concrete_expected_types() {
	$if !macos && !linux {
		return
	}

	cases := [
		FastcNilCase{'alias_field', r'module main
type Handle = voidptr
struct Holder { mut: h Handle }
fn main() { mut s := Holder{}; s.h = nil; assert isnil(s.h); println("ok") }
', false},
		FastcNilCase{'array', r'module main
fn main() { values := [voidptr(0), nil]; assert values.len == 2; assert isnil(values[1]); println("ok") }
', false},
		FastcNilCase{'c_typed', r'module main
struct Node { value int }
fn take(n &Node) bool { return isnil(n) }
fn main() { assert take(nil); println("ok") }
', true},
		FastcNilCase{'comparison', r'module main
fn main() { p := voidptr(0); assert p == nil; assert !(p != nil); println("ok") }
', false},
		FastcNilCase{'comparison_chain', r'module main
fn main() { p := voidptr(0); ready := true; assert p == nil && ready; assert p != nil || ready; println("ok") }
', false},
		FastcNilCase{'array_return', r'module main
fn pointers() []voidptr { return [voidptr(0), nil] }
fn main() { values := pointers(); assert values.len == 2; assert isnil(values[1]); println("ok") }
', false},
		FastcNilCase{'array_field', r'module main
struct Holder { values []voidptr }
fn main() { h := Holder{values: [voidptr(0), nil]}; assert isnil(h.values[1]); println("ok") }
', false},
		FastcNilCase{'static_method', r'module main
struct Tool {}
fn Tool.accept(p voidptr) bool { return isnil(p) }
fn main() { assert Tool.accept(nil); println("ok") }
', false},
		FastcNilCase{'left_comparison', r'module main
fn main() { p := voidptr(0); ready := true; assert nil == p; assert nil != voidptr(1); assert nil == p && ready; println("ok") }
', false},
		FastcNilCase{'left_struct_comparison', r'module main
struct Holder { p voidptr }
fn main() {
 assert nil == Holder{}.p
 assert nil == Holder{p: voidptr(0)}.p
 if nil == Holder{}.p { println("ok") } else { panic("unexpected pointer") }
}
', false},
		FastcNilCase{'left_nested_struct_comparison', r'module main
struct Holder { p voidptr }
struct Wrapper { item Holder }
struct Counter { mut: calls int }
fn touched(mut counter Counter) bool { counter.calls++; return true }
fn main() {
 ready := true
 assert nil == Wrapper{item: Holder{p: voidptr(0)}}.item.p && ready
 mut counter := Counter{}
 assert (nil != Wrapper{item: Holder{p: voidptr(0)}}.item.p && touched(mut counter)) || ready
 assert counter.calls == 0
 println("ok")
}
', false},
		FastcNilCase{'left_alias_struct_comparison', r'module main
type Handle = voidptr
struct Holder { p Handle }
fn main() { ready := true; assert nil == Holder{p: Handle(0)}.p && ready; println("ok") }
', false},
		FastcNilCase{'c_call', r'module main
#include <stdlib.h>
fn C.free(p voidptr)
fn main() { C.free(nil); println("ok") }
', true},
		FastcNilCase{'option_return', r'module main
fn empty() ?voidptr { return nil }
fn main() { p := empty() or { panic("unexpected none") }; assert isnil(p); println("ok") }
', false},
		FastcNilCase{'result_return', r'module main
fn empty() !voidptr { return nil }
fn main() { p := empty() or { panic(err) }; assert isnil(p); println("ok") }
', false},
		FastcNilCase{'multi_return', r'module main
fn pair() (voidptr, bool) { return nil, true }
fn main() { p, ok := pair(); assert isnil(p); assert ok; println("ok") }
', false},
		FastcNilCase{'default', r'module main
struct Holder { p voidptr = nil }
fn main() { holder := Holder{}; assert isnil(holder.p); println("ok") }
', false},
		FastcNilCase{'generic_collision', r'module main
import other
fn consume(p voidptr) bool { return isnil(p) }
fn main() { assert other.marker == 1; assert consume(nil); println("ok") }
', false},
		FastcNilCase{'local', r'module main
fn main() { mut vp := voidptr(0); vp = nil; assert isnil(vp); println("ok") }
', false},
		FastcNilCase{'method', r'module main
struct Item {}
fn (s Item) is_null(p voidptr) bool { return isnil(p) }
fn main() { assert Item{}.is_null(nil); println("ok") }
', false},
		FastcNilCase{'parenthesized', r'module main
fn is_null(p voidptr) bool { return isnil(p) }
fn main() { assert is_null((nil)); println("ok") }
', false},
		FastcNilCase{'return', r'module main
fn empty_pointer() voidptr { return nil }
fn main() { assert isnil(empty_pointer()); println("ok") }
', false},
		FastcNilCase{'variadic', r'module main
fn count(values ...voidptr) int { return values.len }
fn main() { assert count(nil, nil) == 2; println("ok") }
', false},
	]
	// Plain V cases are modules of one program; C interop files and the case with its own
	// v.mod keep projects of their own.
	shared_root := os.join_path(os.vtmp_dir(), 'fastc_nil_modules_${os.getpid()}')
	os.mkdir_all(shared_root)!
	defer { os.rmdir_all(shared_root) or {} }
	mut imports := []string{}
	mut calls := []string{}
	for case in cases {
		if case.c_file || case.name == 'generic_collision' {
			root := os.join_path(os.vtmp_dir(), 'fastc_nil_${case.name}_${os.getpid()}')
			os.mkdir_all(root)!
			defer { os.rmdir_all(root) or {} }
			os.write_file(os.join_path(root, if case.c_file { 'main.c.v' } else { 'main.v' }), case.source)!
			if case.name == 'generic_collision' {
				os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'nil_collision' }")!
				os.mkdir_all(os.join_path(root, 'other'))!
				os.write_file(os.join_path(root, 'other', 'other.v'), 'module other\npub const marker = 1\npub fn consume[T](value T) T { return value }\n')!
			}
			check_fastc_nil_project(case.name, root, 1)
			continue
		}
		module_name := 'case_${case.name}'
		assert case.source.starts_with('module main\n') && case.source.contains('\nfn main() {')
		os.mkdir_all(os.join_path(shared_root, module_name))!
		os.write_file(os.join_path(shared_root, module_name, '${case.name}.v'), 'module ${module_name}\n' +
			case.source.replace_once('\nfn main() {', '\npub fn exercise() {').all_after('module main\n'))!
		imports << 'import ${module_name}'
		calls << '\t${module_name}.exercise()'
	}
	os.write_file(os.join_path(shared_root, 'main.v'), 'module main\n${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n')!
	check_fastc_nil_project('modules', shared_root, calls.len)
}

// check_fastc_nil_project builds `root` with both backends and expects `ok` from each of its
// `cases` programs.
fn check_fastc_nil_project(name string, root string, cases int) {
	for backend in ['c', 'fastc'] {
		executable := os.join_path(root, 'program_${backend}')
		build := cmdexec.run(@VEXE, ['-b', backend, '-nocache', '-gc', 'none', '-o', executable,
			root])
		assert build.exit_code == 0, '${name} ${backend}: ${build.output}'
		run := cmdexec.run(executable, [])
		assert run.exit_code == 0, '${name} ${backend}: ${run.output}'
		assert run.output.split_into_lines() == []string{len: cases, init: 'ok'}, '${name} ${backend}: ${run.output}'
	}
}

@[unsafe]
fn test_fastc_nil_still_rejects_erased_function_and_typed_pointer_storage() {
	$if !macos && !linux {
		return
	}

	sources := [
		'module main\nfn pair() (voidptr, bool) { return voidptr(0), nil }\nfn main() { _, _ = pair() }\n',
		'module main\nfn main() { assert nil == 1 }\n',
		'module main\nfn main() { p := voidptr(1); assert 1 + nil == p }\n',
		'module main\nfn main() { mut callback := fn () {}; callback = nil }\n',
		'module main\nstruct Holder { mut: callback fn () = unsafe { nil } }\nfn main() { mut h := Holder{}; h.callback = nil }\n',
		'module main\ntype Callback = fn ()\nfn main() { mut callback := Callback(fn () {}); callback = nil }\n',
		'module main\nfn take(p &int) {}\nfn main() { take((nil)) }\n',
		'module main\nstruct Holder { p voidptr }\nfn take(p &int) voidptr { return voidptr(p) }\nfn main() { _ = Holder{p: take(nil)} }\n',
	]
	for i, source in sources {
		root := os.join_path(os.vtmp_dir(), 'fastc_nil_negative_${i}_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		os.write_file(os.join_path(root, 'main.v'), source)!
		for backend in ['c', 'fastc'] {
			result := cmdexec.run(@VEXE, ['-b', backend, '-nocache', '-gc', 'none', '-o',
				os.join_path(root, 'program_${backend}'), root])
			assert result.exit_code != 0, '${i} ${backend} unexpectedly accepted nil'
		}
	}
}
