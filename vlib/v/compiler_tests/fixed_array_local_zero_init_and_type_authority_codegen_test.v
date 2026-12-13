import os
import v.tempname

fn test_local_fixed_array_zero_init_declarations_use_direct_c_arrays() {
	root := os.join_path(os.vtmp_dir(), 'v3_fixed_array_local_zero_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	bin := os.join_path(root, 'v3_fixed_array_local_zero')
	src := bin + '.v'
	os.write_file(src, 'module main

type Handle = voidptr

struct Empty {}

type EmptyFixed = [2]Empty

fn local_score() int {
	mut direct := [4]int{}
	direct[0] = 1
	mut wrapped := unsafe { [4]int{} }
	wrapped[1] = 2
	mut handles := unsafe { [32]Handle{} }
	handles[0] = voidptr(0)
	mut nested := unsafe { [2][3]int{} }
	nested[1][2] = 3
	empty := EmptyFixed{}
	handle_score := if handles[0] == voidptr(0) { 4 } else { 0 }
	return direct[0] + wrapped[1] + nested[1][2] + empty.len + handle_score
}

fn main() {
	println(int_str(local_score()))
}
') or {
		panic(err)
	}
	compile := os.exec([@VEXE, src, '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '12'
	generated := os.read_file(bin + '.c') or { panic(err) }
	compact := generated.replace('\t', '').replace(' ', '').replace('\n', '')
	// V `int` is `i64` on 64-bit targets.
	assert compact.contains('i64direct[4]={0};')
		|| compact.contains('i64direct[4];memmove(direct,(i64[4]){0},sizeof(direct));')
		|| compact.contains('i64direct[4];memmove(direct,(i64[4]){0,0,0,0},sizeof(direct));'), generated

	assert compact.contains('i64wrapped[4]={0};') || compact.contains('i64wrapped[4]={0,0,0,0};'), generated
	assert compact.contains('void*handles[32]={0};')
		|| compact.contains('void*handles[32]={0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0};'), generated

	assert compact.contains('i64nested[2][3]={0};')
		|| compact.contains('i64nested[2][3]={{0,0,0},{0,0,0}};'), generated
	// Check only `local_score`: platform helpers linked from vlib (such as the glibc
	// backtrace reader) may legitimately keep a fixed array on the heap.
	body_start := generated.index('local_score(void) {') or {
		panic('missing local_score definition:\n${generated}')
	}
	body_end := generated.index_after('\n}\n', body_start) or { generated.len }
	body := generated[body_start..body_end]
	assert !body.contains(' = (Array_fixed_'), body
	assert !body.contains('Array_fixed_voidptr_32 handles'), body
}

fn test_struct_field_rejects_pointer_to_fixed_array_alias() {
	root := os.join_path(os.vtmp_dir(), 'v3_fixed_array_struct_field_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	bin := os.join_path(root, 'v3_fixed_array_struct_field')
	src := bin + '.v'
	os.write_file(src, 'module main

type Arr = [2]int

struct Foo {
	arr Arr
}

fn main() {
	a := Arr{}
	foo := Foo{
		arr: &a
	}
	println(foo.arr.len)
}
') or {
		panic(err)
	}
	compile := os.exec([@VEXE, '-nocache', src, '-b', 'c', '-o', bin])
	assert compile.exit_code != 0, compile.output
	assert compile.output.contains('cannot assign to field `arr`: expected `Arr`, not `&Arr`'), compile.output

	assert !compile.output.contains('C compilation failed'), compile.output
}

fn test_fixed_array_pointer_assignment_targets_element() {
	root := os.join_path(os.vtmp_dir(), 'v3_fixed_array_pointer_assignment_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	os.write_file(src, 'fn pair() (int, int) {
	return 5, 6
}

fn update(values &[3]int) {
	unsafe {
		values[1] = 40
		values[1] += 2
		values[0], values[2] = pair()
	}
}

fn main() {
	mut values := [1, 2, 3]!
	unsafe {
		update(&values)
		println(values[0] + values[1] + values[2])
	}
}
') or {
		panic(err)
	}
	bin := os.join_path(root, 'program')
	compile := os.exec([@VEXE, '-nocache', '-no-parallel', '-keepc', '-b', 'c', '${src}', '-o',
		bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '53', run.output

	generated := os.read_file(bin + '.c') or { panic(err) }
	compact := generated.replace('\t', '').replace(' ', '').replace('\n', '')
	assert compact.contains('(*values)[1]=40;'), generated
	assert compact.contains('(*values)[1]+=2;'), generated
	assert compact.contains('(*values)[0]='), generated
	assert compact.contains('(*values)[2]='), generated
}

fn type_authority_write_file(root string, rel string, src string) {
	path := os.join_path(root, rel)
	os.mkdir_all(os.dir(path)) or { panic(err) }
	os.write_file(path, src) or { panic(err) }
}

fn type_authority_write_project(root string) {
	type_authority_write_file(root, 'dep/dep.v', 'module dep

pub struct Color {
pub:
	r int
}

pub const white = Color{
	r: 9
}

pub struct TextCfg {
pub:
	color Color
}

pub fn choose(flag bool, fallback Color) TextCfg {
	return TextCfg{
		color: if flag { white } else { fallback }
	}
}
')
	type_authority_write_file(root, 'fixture/fixture.v', 'module fixture

pub struct Thing {
pub:
	n int
}

pub const vals = [
	Thing{
		n: 11
	},
	Thing{
		n: 12
	},
	Thing{
		n: 13
	},
]

pub fn pointer_score(idx int) int {
	first := Thing{
		n: 3
	}
	second := Thing{
		n: 4
	}
	third := Thing{
		n: 5
	}
	mut ptrs := [3]&Thing{}
	ptrs[0] = &first
	ptrs[1] = &second
	ptrs[2] = &third
	item := ptrs[idx]
	return item.n
}

pub fn value_score(idx int) int {
	item := vals[idx]
	return item.n
}

pub fn local_fixed_score() int {
	mut fixed := [3]Thing{}
	fixed[1] = Thing{
		n: 17
	}
	return fixed[1].n
}
')
	type_authority_write_file(root, 'main.v', 'module main

import dep
import fixture

struct Color {
	wrong int
}

fn main() {
	picked := dep.choose(false, dep.Color{
		r: 5
	})
	score := picked.color.r + fixture.pointer_score(2) + fixture.value_score(1) + fixture.local_fixed_score() +
		sizeof(Color) - sizeof(Color)
	println(int_str(score))
}
')
}

fn test_imported_type_authority_for_if_expr_and_fixed_array_index() {
	root := os.join_path(os.vtmp_dir(), 'v3_type_authority_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	type_authority_write_project(root)
	bin := os.join_path(root, 'out')
	compile := os.exec([@VEXE, '-nocache', root, '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '39'

	generated := os.read_file(bin + '.c') or { panic(err) }
	assert generated.contains('dep__Color __if_val_'), generated
	assert !generated.contains('\n\tColor __if_val_'), generated
	assert !generated.contains('\nColor __if_val_'), generated
	assert !generated.contains('main__Color __if_val_'), generated

	assert generated.contains('fixture__Thing* ptrs[3];'), generated
	assert generated.contains('fixture__Thing* item = ptrs[v_fixed_index(idx, 3)];'), generated
	assert generated.contains('fixture__Thing item = (*(fixture__Thing*)array_get(fixture__vals, idx));'), generated
	assert !generated.contains('Array_fixed_fixture__Thingptr_3 item'), generated
	assert !generated.contains('Array_fixed_fixture__Thing_3 item'), generated
	assert generated.contains('fixture__Thing fixed[3];'), generated
}
