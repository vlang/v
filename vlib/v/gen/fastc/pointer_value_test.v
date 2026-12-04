import os
import time
import v.cmdexec

const pointer_value_source = 'module main

interface INode {
	tag() int
}

struct Node {
	n int
}

fn (n Node) tag() int {
	return n.n
}

struct ArrayNode {
mut:
	n int
}

fn use(n &ArrayNode) int {
	return n.n
}

fn first(mut nodes [2]&ArrayNode) int {
	return nodes[0].n
}

fn check_array() {
	mut p := &ArrayNode{n: 7}
	q := &ArrayNode{n: 9}
	mut a := [p, q]!
	p.n = 11
	println(use(a[0]))
	println(a[1].n)
	println(first(mut a))
}

fn check_interface() {
	p := &Node{n: 7}
	x := INode(p)
	if x is &Node && x == p {
		println("identity")
	}
}

fn check_interface_body() {
	p := &Node{n: 7}
	q := &Node{n: 9}
	x := INode(p)
	z := INode(q)
	if x is &Node && true { assert x == p; println(x.n) }
	if x is &Node && z is &Node { assert x == p; assert z == q; println(z.n) }
	y := if x is &Node && true { x } else { p }
	assert y == p
	println(y.n)
	w := if x is &Node && z is &Node { z } else { q }
	assert w == q
	println(w.n)
}

fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_POINTER_VALUE_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"array" { check_array() }
		"interface" { check_interface() }
		"interface_body" { check_interface_body() }
		else { panic("unknown test case") }
	}
}
'

const pointer_value_root = os.join_path(os.vtmp_dir(),
	'fastc_pointer_value_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(pointer_value_root) or {}
}

fn pointer_value_program(backend string) string {
	root := pointer_value_root
	program := os.join_path(root, 'program_${backend}')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root) or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), pointer_value_source) or { panic(err) }
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-gc', 'none', '-nocache', '-o',
		program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, '${backend}: ${build.output}'
	return program
}

fn fastc_assert_pointer_program(name string, expected string) {
	for backend in ['c', 'fastc'] {
		run := cmdexec.run_in_merged_with_env(pointer_value_program(backend), [], '', {
			'FASTC_POINTER_VALUE_CASE': name
		})
		assert run.exit_code == 0, '${backend}: ${run.output}'
		assert run.output.trim_space() == expected, '${backend}: ${run.output}'
	}
}

fn test_fastc_local_fixed_arrays_preserve_pointer_elements() {
	$if !macos && !linux {
		return
	}
	fastc_assert_pointer_program('array', '11\n9\n11')
}

fn test_fastc_narrowed_interface_reference_compares_pointer_identity() {
	$if !macos && !linux {
		return
	}
	fastc_assert_pointer_program('interface', 'identity')
}

fn test_fastc_narrowed_interface_references_preserve_whole_branch_values() {
	$if !macos && !linux {
		return
	}
	fastc_assert_pointer_program('interface_body', '7\n9\n7\n9')
}
