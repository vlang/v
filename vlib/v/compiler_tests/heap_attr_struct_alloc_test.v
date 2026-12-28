import os
import v.cmdexec
import v.tempname

// Regression coverage for #28084: a `@[heap]`-tagged struct must always be
// heap-allocated at its own declaration (`t := Test{}`), not only when its
// address is later taken (`&Test{}`). Per doc/docs.md, `@[heap]` is meant as
// an unconditional promise used for escape-safety, but nothing in
// transform/codegen enforced it for plain declarations before this fix -
// heap_attr_struct_type/transform_decl_assign_stmt now hook the existing
// escape-analysis heap-promotion path (heap_escaping_source_decl)
// unconditionally for such types.

const heap_attr_root = os.join_path(os.vtmp_dir(), 'v_heap_attr_runtime_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(heap_attr_root) or {}
}

// Each runtime case has its own Test struct. Compile the modules together on
// first use, then run each case in its own process.
fn heap_attr_run_good(name string) !string {
	root := heap_attr_root
	out := os.join_path(root, 'app' + $if windows { '.exe' } $else { '' })
	if !os.is_file(out) {
		for path, source in heap_attr_files {
			file := os.join_path(root, path)
			os.mkdir_all(os.dir(file))!
			os.write_file(file, source)!
		}
		compile := cmdexec.run(@VEXE, [os.join_path(root, 'main.v'), '-b', 'c', '-o', out])
		assert compile.exit_code == 0, '${name}: compile failed\n${compile.output}'
		assert !compile.output.contains('C compilation failed'), '${name}: C compilation failed\n${compile.output}'
	}
	run := cmdexec.run(out, [name])
	assert run.exit_code == 0, '${name}: run failed\n${run.output}'
	return run.output.trim_space()
}

// heap_attr_generated_c translates `src` to C only (no cc invocation), so
// tests can inspect the generated storage/allocation shape directly instead
// of inferring it indirectly from runtime behavior.
fn heap_attr_generated_c(name string, src string) string {
	dir := os.join_path(os.vtmp_dir(), 'v_heap_attr_${tempname.unique_token()}')
	os.mkdir(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	base := os.join_path(dir, 'v_${name}')
	src_path := base + '.v'
	c_path := base + '.c'
	os.write_file(src_path, src) or { panic(err) }
	translate := cmdexec.run(@VEXE, [src_path, '-b', 'c', '-o', c_path])
	assert translate.exit_code == 0, '${name}: translate to C failed\n${translate.output}'
	return os.read_file(c_path) or { panic(err) }
}

// A plain `t := Test{}` declaration of a `@[heap]`-tagged struct must
// allocate `t` itself on the heap (a pointer-typed local backed by a real
// allocation), while an otherwise-identical non-tagged struct keeps its
// ordinary stack-value declaration.
fn test_heap_attr_struct_decl_is_heap_allocated() {
	c_src := heap_attr_generated_c('heap_attr_decl_shape',
		'@[heap]\nstruct Tagged {\nmut:\n\tval int\n}\n\nstruct Plain {\nmut:\n\tval int\n}\n\nfn main() {\n\ttagged := Tagged{val: 5}\n\tplain := Plain{val: 5}\n\tprintln(tagged.val + plain.val)\n}\n')
	assert c_src.contains('main__Tagged* tagged = (main__Tagged*)memdup_noscan('), 'expected heap allocation for @[heap]-tagged struct decl, got:\n${c_src}'

	assert c_src.contains('main__Plain plain = (main__Plain){'), 'expected plain stack-value decl for untagged struct, got:\n${c_src}'
}

// `y := t` from a `@[heap]` struct must produce an independent deep copy,
// not a second reference to the same heap block - mutating the copy must
// not be visible through the original.
fn test_heap_attr_struct_assign_is_deep_copy() {
	out := heap_attr_run_good('deep_copy')!
	assert out == '1\n99'
}

// String interpolation of a heap-promoted local must read its pointed-to
// value, not print pointer/nil-check machinery - a heap-promoted local is
// still read as a plain value everywhere else (pointer_value_rvalues).
fn test_heap_attr_struct_string_interpolation() {
	out := heap_attr_run_good('string_interp')!
	assert out.starts_with('7\n')
	assert out.contains('name:')
	assert out.contains('val: 7')
}

// The heap promise must survive the declaring function returning - a
// pointer obtained from a `@[heap]` local remains valid and correct after
// its enclosing scope has returned, matching the escape-safety guarantee
// documented for `@[heap]`.
fn test_heap_attr_struct_pointer_survives_declaring_scope() {
	out := heap_attr_run_good('escape_safety')!
	assert out == '42'
}

// Exact reproduction of the #28084 report: a `@[heap]`-tagged struct with a
// large fixed-array field, declared with a plain `t := Test{}`, then summed
// via `for i in &t.buf` - both fixes together must compile and run correctly.
fn test_heap_attr_issue_28084_exact_repro() {
	out := heap_attr_run_good('issue_28084')!
	assert out == 'true'
}

// Keep the interpolated Test in main so its printed name stays unqualified.
const heap_attr_files = {
	'main.v':               r"module main

import deep_copy
import escape_safety
import issue_28084

@[heap]
struct Test {
mut:
	name string
	val  int
}

fn string_interp() {
	t := Test{name: 'x', val: 7}
	println('${t.val}')
	println(t)
}

fn main() {
	match arguments()[1] {
		'deep_copy' { deep_copy.exercise() }
		'string_interp' { string_interp() }
		'escape_safety' { escape_safety.exercise() }
		'issue_28084' { issue_28084.exercise() }
		else { panic('unknown heap case') }
	}
}
"
	'deep_copy/case.v':     'module deep_copy

@[heap]
struct Test {
mut:
	val int
}

pub fn exercise() {
	t := Test{val: 1}
	mut y := t
	y.val = 99
	println(t.val)
	println(y.val)
}
'
	'escape_safety/case.v': 'module escape_safety

@[heap]
struct Test {
mut:
	val int
	pad [256]u8
}

fn make(v int) &Test {
	t := Test{val: v}
	return &t
}

fn other_work() int {
	mut junk := [256]u8{}
	for i in 0 .. junk.len {
		junk[i] = u8(i)
	}
	return int(junk[255])
}

pub fn exercise() {
	r := make(42)
	_ = other_work()
	println(r.val)
}
'
	'issue_28084/case.v':   'module issue_28084

struct Item {
mut:
	x f32
}

@[heap]
struct Test {
mut:
	buf [100000]Item
}

pub fn exercise() {
	mut t := Test{}
	for i in 0 .. 100000 {
		t.buf[i] = Item{x: f32(i)}
	}
	mut sum := f32(0)
	for i in &t.buf {
		sum += i.x
	}
	println(sum > f32(4_999_000_000))
}
'
}
