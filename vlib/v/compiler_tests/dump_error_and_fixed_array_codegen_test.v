import os
import v.tempname

fn dump_expr_compact_c(s string) string {
	return s.replace('\t', '').replace(' ', '').replace('\n', '')
}

fn dump_expr_run(bin string, args []string) (string, string) {
	mut process := os.new_process(bin)
	process.set_args(args)
	process.set_redirect_stdio()
	process.wait()
	stdout := process.stdout_slurp().trim_space()
	stderr := process.stderr_slurp().trim_space()
	exit_code := process.code
	process.close()
	assert exit_code == 0, 'stdout:\n${stdout}\nstderr:\n${stderr}'
	return stdout, stderr
}

fn test_dump_expr_codegen_and_output() {
	dir := os.join_path(os.vtmp_dir(), 'v_dump_expr_${tempname.unique_token()}')
	os.mkdir(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	bin := os.join_path(dir, 'v_dump_expr_checks')
	src := bin + '.v'
	source := "module main

fn f() int {
	return dump(3)
}

fn take_int(n int) int {
	return n + 1
}

fn bump(n int) int { println('side'); return n + 1 }

fn check_transparent() {
	x := dump(1 + 2)
	assert x == 3
	mut n := 4
	n = dump(n + 2)
	assert n == 6
	assert f() == 3
	y := take_int(dump(6))
	assert y == 7
	z := dump(bump(0))
	assert z == 1
	println(int_str(x + n + f() + y + z))
}

fn check_stderr() {
	value := dump(3)
	println(int_str(value + 4))
}

fn check_pointer() {
	i := 42
	dump(i)
	ir := &i
	dump(ir)
	irr := &ir
	dump(irr)
	irrr := &irr
	dump(irrr)
}

fn main() {
	match arguments()[1] {
		'transparent' { check_transparent() }
		'stderr' { check_stderr() }
		'pointer' { check_pointer() }
		else { panic('unknown dump fixture') }
	}
}
"
	os.write_file(src, source) or { panic(err) }
	compile := os.exec([@VEXE, '-no-parallel', '-nocache', '-b', 'c', '-o', bin, src])
	assert compile.exit_code == 0, compile.output

	stdout, stderr := dump_expr_run(bin, ['transparent'])
	assert stdout.split_into_lines() == ['side', '20'], stdout
	assert stderr.len > 0

	label_stdout, label_stderr := dump_expr_run(bin, ['stderr'])
	assert label_stdout == '7', label_stdout
	assert label_stderr.ends_with('] 3: 3'), label_stderr

	pointer_stdout, pointer_stderr := dump_expr_run(bin, ['pointer'])
	assert pointer_stdout == '', pointer_stdout
	lines := pointer_stderr.split_into_lines()
	assert lines.len == 4, pointer_stderr
	assert lines[0].ends_with('] i: 42'), pointer_stderr
	assert lines[1].ends_with('] ir: &42'), pointer_stderr
	assert lines[2].ends_with('] irr: &&42'), pointer_stderr
	assert lines[3].ends_with('] irrr: &&&42'), pointer_stderr

	generated := os.read_file(bin + '.c') or { panic(err) }
	assert !generated.contains('dump('), generated
	assert !generated.contains('= ;'), generated
	transparent := dump_expr_compact_c(generated.all_after(' check_transparent(void) {').all_before('\n}'))
	returning := dump_expr_compact_c(generated.all_after(' f(void) {').all_before('\n}'))
	label := dump_expr_compact_c(generated.all_after(' check_stderr(void) {').all_before('\n}'))
	// V int is i64 on 64-bit targets, so literal arithmetic widens before evaluation.
	assert transparent.contains('i64__dump_0=((i64)(1)+(2));'), transparent
	assert transparent.contains('i64__dump_1=n+2;'), transparent
	assert transparent.contains('n=__dump_1;'), transparent
	assert transparent.contains('take_int(__dump_2)'), transparent
	assert transparent.contains('i64__dump_3=bump(0);'), transparent
	assert returning.contains('return__dump_0;'), returning
	// The label and value are joined with string__plus or a stack-buffered string_plus_many.
	assert label.contains('eprintln(string__plus(')
		|| label.contains('eprintln(({string__j'), label
}

fn test_dump_expr_respects_nop_dump_and_preserves_evaluation() {
	dir := os.join_path(os.vtmp_dir(), 'v_dump_expr_${tempname.unique_token()}')
	os.mkdir(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	bin := os.join_path(dir, 'v_dump_expr_nop_dump')
	src := bin + '.v'
	source := [
		'module main',
		'',
		'fn bump(mut calls []int) int {',
		'	calls[0]++',
		'	return 42',
		'}',
		'',
		'fn main() {',
		'	mut calls := [0]',
		'	value := dump(bump(mut calls))',
		"	println('\${value}:\${calls[0]}')",
		'}',
	].join('\n')
	os.write_file(src, source) or { panic(err) }
	compile := os.exec([@VEXE, '-no-parallel', '-nocache', '-d', 'nop_dump', '-b', 'c', '-o', bin,
		src])
	assert compile.exit_code == 0, compile.output

	stdout, stderr := dump_expr_run(bin, [])
	assert stdout == '42:1', stdout
	assert stderr == '', stderr

	generated := os.read_file(bin + '.c') or { panic(err) }
	assert !generated.contains('bump(mut calls): '), generated
	assert dump_expr_compact_c(generated).count('bump(&calls)') == 1, generated
}

fn test_ierror_str_uses_builtin_formatter() {
	root := os.join_path(os.vtmp_dir(), 'v_ierror_str_codegen_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }

	src := os.join_path(root, 'v_ierror_str_codegen_input.v')
	os.write_file(src, "fn fail_code(code int) !int {
	return error_with_code('hi', code)
}

fn fail_zero() !int {
	return error_with_code('hi', 0)
}

fn render(err IError) string {
	return err.str()
}

fn main() {
	fail_code(137) or {
		assert err.str() == 'hi; code: 137'
		assert err.msg() == 'hi'
		assert err.code() == 137
		assert render(err) == 'hi; code: 137'
	}
	fail_zero() or {
		assert err.str() == 'hi'
		assert err.msg() == 'hi'
		assert err.code() == 0
		assert render(err) == 'hi'
	}
	println('ok')
}
") or {
		panic(err)
	}

	bin := os.join_path(root, 'v_ierror_str_codegen_input')
	compile := os.exec([@VEXE, '-nocache', '${src}', '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output

	c_code := os.read_file(bin + '.c') or { panic(err) }
	assert c_code.contains('IError__str(err)'), c_code
	assert c_code.contains('return IError__str(err);'), c_code
	assert !c_code.contains('string__eq(err.message'), c_code
	// The interface method still receives the address of the typed receiver.
	assert c_code.contains('IError__msg(&err)'), c_code
	assert c_code.contains('err.code'), c_code

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'
}

const fixed_array_root = os.join_path(os.vtmp_dir(), 'v_fixed_array_cases_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(fixed_array_root) or {}
}

// Build on first use so either fixed-array test can run independently.
fn run_fixed_array_case(name string, expected string) !string {
	bin := os.join_path(fixed_array_root, 'out') + $if windows { '.exe' } $else { '' }
	if !os.is_file(bin) {
		os.mkdir_all(fixed_array_root)!
		type_authority_write_project(fixed_array_root)
		compile := os.exec([@VEXE, '-nocache', fixed_array_root, '-b', 'c', '-o', bin])
		assert compile.exit_code == 0, compile.output
	}
	run := os.exec([bin, name])
	assert run.exit_code == 0, '${name}: ${run.output}'
	assert run.output.trim_space() == expected, '${name}: ${run.output}'
	return os.read_file(bin + '.c')!
}

const local_fixed_array_source = 'module main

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
'

fn test_local_fixed_array_zero_init_declarations_use_direct_c_arrays() {
	generated := run_fixed_array_case('local', '12')!
	// Check only `local_score`: platform helpers linked from vlib (such as the glibc
	// backtrace reader) may legitimately keep a fixed array on the heap.
	body_start := generated.index('local_score(void) {') or {
		panic('missing local_score definition:\n${generated}')
	}
	body_end := generated.index_after('\n}\n', body_start) or { generated.len }
	body := generated[body_start..body_end]
	compact := dump_expr_compact_c(body)
	// V `int` is `i64` on 64-bit targets.
	assert compact.contains('i64direct[4]={0};')
		|| compact.contains('i64direct[4];memmove(direct,(i64[4]){0},sizeof(direct));')
		|| compact.contains('i64direct[4];memmove(direct,(i64[4]){0,0,0,0},sizeof(direct));'), body

	assert compact.contains('i64wrapped[4]={0};') || compact.contains('i64wrapped[4]={0,0,0,0};'), body
	assert compact.contains('void*handles[32]={0};')
		|| compact.contains('void*handles[32]={0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0};'), body

	assert compact.contains('i64nested[2][3]={0};')
		|| compact.contains('i64nested[2][3]={{0,0,0},{0,0,0}};'), body
	assert !body.contains(' = (Array_fixed_'), body
	assert !body.contains('Array_fixed_voidptr_32 handles'), body
}

fn test_struct_field_rejects_pointer_to_fixed_array_alias() {
	root := os.join_path(os.vtmp_dir(), 'v_fixed_array_struct_field_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	bin := os.join_path(root, 'v_fixed_array_struct_field')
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
	root := os.join_path(os.vtmp_dir(), 'v_fixed_array_pointer_assignment_${tempname.unique_token()}')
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
	type_authority_write_file(root, 'local.v', local_fixed_array_source)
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
	mut ptrs := unsafe { [3]&Thing{} }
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

fn check_imported() {
	picked := dep.choose(false, dep.Color{
		r: 5
	})
	score := picked.color.r + fixture.pointer_score(2) + fixture.value_score(1) + fixture.local_fixed_score() +
		sizeof(Color) - sizeof(Color)
	println(int_str(score))
}

fn main() {
	match arguments()[1] {
		"local" { println(int_str(local_score())) }
		"imported" { check_imported() }
		else { panic("unknown fixed array case") }
	}
}
')
}

fn test_imported_type_authority_for_if_expr_and_fixed_array_index() {
	generated := run_fixed_array_case('imported', '39')!
	assert generated.contains('dep__Color __Iv_'), generated
	assert !generated.contains('\n\tColor __Iv_'), generated
	assert !generated.contains('\nColor __Iv_'), generated
	assert !generated.contains('main__Color __Iv_'), generated

	assert generated.contains('fixture__Thing* ptrs[3] = {0};'), generated
	assert generated.contains('fixture__Thing* item = ptrs[v_fixed_index(idx, 3)];'), generated
	assert generated.contains('fixture__Thing item = (*(fixture__Thing*)array_get(fixture__vals, idx));'), generated
	assert !generated.contains('Array_fixed_fixture__Thingptr_3 item'), generated
	assert !generated.contains('Array_fixed_fixture__Thing_3 item'), generated
	assert generated.contains('fixture__Thing fixed[3];'), generated
}
