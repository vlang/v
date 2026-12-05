module main

import os
import v.cmdexec

const fastc_nil_context_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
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
	// Group the cases as imported modules. FastC builds the .c.v cases together
	// in a standalone project. The collision case keeps its own v.mod under both backends.
	shared_root := os.join_path(os.vtmp_dir(), 'fastc_nil_modules_${os.getpid()}')
	fastc_c_root := os.join_path(shared_root, 'fastc_c')
	os.mkdir_all(fastc_c_root)!
	defer { os.rmdir_all(shared_root) or {} }
	mut fastc_c_calls := []string{}
	for case in cases {
		suffix := if case.c_file { '.c.v' } else { '.v' }
		if case.name == 'generic_collision' {
			root := os.join_path(os.vtmp_dir(), 'fastc_nil_${case.name}_${os.getpid()}')
			os.mkdir_all(root)!
			defer { os.rmdir_all(root) or {} }
			os.write_file(os.join_path(root, 'main.v'), case.source)!
			os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'nil_collision' }")!
			os.mkdir_all(os.join_path(root, 'other'))!
			os.write_file(os.join_path(root, 'other', 'other.v'), 'module other\npub const marker = 1\npub fn consume[T](value T) T { return value }\n')!
			check_fastc_nil_project(case.name, root, 'c', 1)
			check_fastc_nil_project(case.name, root, 'fastc', 1)
			continue
		}
		module_name := 'case_${case.name}'
		assert case.source.starts_with('module main\n') && case.source.contains('\nfn main() {')
		if case.c_file {
			entry := 'exercise_${case.name}'
			os.write_file(os.join_path(fastc_c_root, '${case.name}.c.v'),
				case.source.replace_once('\nfn main() {', '\nfn ${entry}() {'))!
			fastc_c_calls << '\t${entry}()'
		}
		os.mkdir_all(os.join_path(shared_root, module_name))!
		os.write_file(os.join_path(shared_root, module_name, '${case.name}${suffix}'), 'module ${module_name}\n' +
			case.source.replace_once('\nfn main() {', '\npub fn exercise() {').all_after('module main\n'))!
	}
	os.write_file(os.join_path(fastc_c_root, 'main.c.v'),
		'module main\n\nfn main() {\n${fastc_c_calls.join('\n')}\n}\n')!
	check_fastc_nil_project('standalone_c', fastc_c_root, 'fastc', fastc_c_calls.len)
	for backend in ['c', 'fastc'] {
		group := cases.filter(it.name != 'generic_collision' && (backend == 'c' || !it.c_file))
		imports := group.map('import case_${it.name}').join('\n')
		calls := group.map('\tcase_${it.name}.exercise()').join('\n')
		os.write_file(os.join_path(shared_root, 'main.v'), 'module main\n${imports}\n\nfn main() {\n${calls}\n}\n')!
		check_fastc_nil_project('modules', shared_root, backend, group.len)
	}
}

// check_fastc_nil_project builds root with backend and checks that each case prints ok.
fn check_fastc_nil_project(name string, root string, backend string, cases int) {
	executable := os.join_path(root, 'program_${backend}')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-nocache', '-gc', 'none', '-o',
		executable, root], '', fastc_nil_context_compiler_env)
	assert build.exit_code == 0, '${name} ${backend}: ${build.output}'
	run := cmdexec.run(executable, [])
	assert run.exit_code == 0, '${name} ${backend}: ${run.output}'
	assert run.output.split_into_lines() == []string{len: cases, init: 'ok'}, '${name} ${backend}: ${run.output}'
}

struct FastcNilRejection {
	name       string
	source     string
	diagnostic string
}

fn test_fastc_nil_still_rejects_erased_function_and_typed_pointer_storage() {
	$if !macos && !linux {
		return
	}

	cases := [
		FastcNilRejection{
			name:       'tuple_return'
			source:     'module main\nfn pair() (voidptr, bool) { return voidptr(0), nil }\nfn main() { _, _ = pair() }\n'
			diagnostic: 'cannot return `voidptr` as `bool`'
		},
		FastcNilRejection{
			name:       'integer_compare'
			source:     'module main\nfn main() { assert nil == 1 }\n'
			diagnostic: 'cannot compare with `nil`'
		},
		FastcNilRejection{
			name:       'pointer_arithmetic'
			source:     'module main\nfn main() { p := voidptr(1); assert 1 + nil == p }\n'
			diagnostic: 'cannot use `+` with `nil`'
		},
		FastcNilRejection{
			name:       'function_value'
			source:     'module main\nfn main() { mut callback := fn () {}; callback = nil }\n'
			diagnostic: 'cannot assign to `callback`'
		},
		FastcNilRejection{
			name:       'callback_field'
			source:     'module main\nstruct CallbackHolder { mut: callback fn () = unsafe { nil } }\nfn main() { mut h := CallbackHolder{}; h.callback = nil }\n'
			diagnostic: 'cannot assign to `h.callback`'
		},
		FastcNilRejection{
			name:       'function_alias'
			source:     'module main\ntype Callback = fn ()\nfn main() { mut callback := Callback(fn () {}); callback = nil }\n'
			diagnostic: 'cannot assign to `callback`'
		},
		FastcNilRejection{
			name:       'grouped_argument'
			source:     'module main\nfn take(p &int) {}\nfn main() { take((nil)) }\n'
			diagnostic: '`nil` is only allowed in `unsafe` code'
		},
		FastcNilRejection{
			name:       'struct_argument'
			source:     'module main\nstruct PointerHolder { p voidptr }\nfn pointer_value(p &int) voidptr { return voidptr(p) }\nfn main() { _ = PointerHolder{p: pointer_value(nil)} }\n'
			diagnostic: '`nil` is only allowed in `unsafe` code'
		},
	]
	root := os.join_path(os.vtmp_dir(), 'fastc_nil_negative_${os.getpid()}')
	c_root := os.join_path(root, 'c')
	os.mkdir_all(c_root)!
	defer { os.rmdir_all(root) or {} }

	mut calls := []string{cap: cases.len}
	for case in cases {
		// FastC stops at the first parser error. Compile each case on its own.
		fastc_root := os.join_path(root, case.name)
		os.mkdir_all(fastc_root)!
		os.write_file(os.join_path(fastc_root, 'main.v'), case.source)!
		result := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none',
			'-o', os.join_path(fastc_root, 'program'), fastc_root], '', fastc_nil_context_compiler_env)
		assert result.exit_code != 0, '${case.name} fastc unexpectedly accepted nil'

		os.write_file(os.join_path(c_root, '${case.name}.v'),
			case.source.replace_once('\nfn main() {', '\nfn reject_${case.name}() {'))!
		calls << '\treject_${case.name}()'
	}

	// The C checker reports all cases together. Match an error to each source.
	os.write_file(os.join_path(c_root, 'main.v'),
		'module main\n\nfn main() {\n${calls.join('\n')}\n}\n')!
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'c', '-nocache', '-gc', 'none', '-o',
		os.join_path(c_root, 'program'), c_root], '', fastc_nil_context_compiler_env)
	assert result.exit_code != 0, 'c unexpectedly accepted nil'
	lines := result.output.split_into_lines()
	for case in cases {
		assert lines.any(it.contains('${case.name}.v:') && it.contains('error:') && it.contains(case.diagnostic)), result.output
	}
}
