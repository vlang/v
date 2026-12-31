import os
import v.cmdexec

// The data of `v.reflection` is thousands of registrations with nested literals. In one function
// they took Clang 6 seconds without optimization, and 15 with -O3.
fn test_reflection_data_is_not_in_one_function() {
	root := os.join_path(os.vtmp_dir(), 'reflection_vinit_size_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import v.reflection

@["marked"]
fn marked(a int, b string) !string { return b + a.str() }

struct Part { x int @[json: "y"] }

enum Kind { one two }

type Any = Part | Kind | int

fn main() {
	println(reflection.get_funcs().filter(it.name == "marked" && it.args.len == 2).len)
	println(reflection.get_structs().filter(it.name == "Part").len)
	println(reflection.get_enums().filter(it.name == "Kind").len)
	println(reflection.get_sum_types().filter(it.name == "Any").len)
	println(reflection.get_modules().map(it.name).contains("builtin"))
}
')!
	mut modes := [['-b', 'c'], ['-parallel-cc']]
	$if !windows {
		modes << [['-cc', 'cc']]
	}
	mut builds := []thread os.Result{}
	mut programs := []string{}
	for i, mode in modes {
		program := os.join_path(root, 'main_${i}')
		programs << program
		builds << spawn cmdexec.run(@VEXE, ['-nocache', ...mode, '-o', program, source])
	}
	for i, built in builds.wait() {
		mode := modes[i]
		assert built.exit_code == 0, '${mode}: ${built.output}'
		ran := cmdexec.run(programs[i] + parallel_transform_exe_suffix, [])
		assert ran.exit_code == 0, '${mode}: ${ran.output}'
		assert ran.output.trim_space().split_into_lines() == ['1', '1', '1', '1', 'true'], '${mode}: ${ran.output}'
	}
	// Inspect the complete C translation unit retained by the first build.
	generated := programs[0] + '.c'
	mut largest := 0
	mut size := 0
	mut pieces := 0
	for line in os.read_lines(generated)! {
		if line.len > 0 && !line[0].is_space() {
			size = 0
			if line.starts_with('void _v_reflection_data_') && line.ends_with(') {') {
				pieces++
			}
		}
		size += line.len
		if size > largest {
			largest = size
		}
	}
	assert pieces > 10
	// The largest registration is one of a type with many methods.
	assert largest < 200_000, largest.str()
}

// Keep the memo's initialization compact: expanding all 2048 CallInfo defaults
// into one C function makes an optimized parallel self-build spend minutes there.
fn test_body_resolve_memo_initializer_stays_compact() {
	root := os.join_path(os.vtmp_dir(), 'body_resolve_memo_codegen_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import v.flat
import v.types

fn main() {
	ast := flat.FlatAst.new()
	checker := types.TypeChecker.new(&ast)
	checker.arm_body_resolve_memo(0, 0)
}
')!
	c_path := os.join_path(root, 'main.c')
	build := os.exec([@VEXE, '-nocache', '-gc', 'none', '-o', c_path, source])
	assert build.exit_code == 0, build.output
	generated := os.read_file(c_path)!
	mut body := ''
	for line in generated.split_into_lines() {
		if line.starts_with('void types__TypeChecker__arm_body_resolve_memo(')
			&& line.ends_with(' {') {
			body = generated.all_after(line).all_before('\n}')
			break
		}
	}
	assert body.len > 0, 'missing arm_body_resolve_memo definition'
	assert body.len < 16 * 1024, 'memo initializer generated ${body.len} bytes of C'
}

// os.exec runs an absolute path as written, without adding `.exe`.
const parallel_transform_exe_suffix = $if windows { '.exe' } $else { '' }

// Compare C-only builds with each other. An executable build can select different
// compiler-specific helpers, so give it its own output while the C builds run.
fn generate_c_for_job_counts(source string, counts []string, build_jobs string, flags []string) string {
	root := os.dir(source)
	mut builds := []thread os.Result{}
	for jobs in counts {
		output := os.join_path(root, 'main_${jobs}.c')
		builds << spawn cmdexec.run_in_merged_with_env(@VEXE, [...flags, '-nocache', '-o', output,
			source], root, {
			'VJOBS': jobs
		})
	}
	exe := os.join_path(root, 'program' + parallel_transform_exe_suffix)
	built := cmdexec.run_in_merged_with_env(@VEXE, [...flags, '-nocache', '-o', exe, source],
		root, {
			'VJOBS': build_jobs
		})
	for i, result in builds.wait() {
		assert result.exit_code == 0, 'VJOBS=${counts[i]}: ${result.output}'
	}
	assert built.exit_code == 0, 'VJOBS=${build_jobs}: ${built.output}'
	return exe
}

const soa_parallel_source = "@[soa]
struct Particle {
	id   int
	name string
}

@[typedef]
struct C.Particle_SOA {
	len  int
	cap  int
	id   &int
	name &string
}

fn C.Particle_SOA_new(int, int) C.Particle_SOA
fn C.Particle_SOA_push(&C.Particle_SOA, Particle)
fn C.Particle_SOA_get(C.Particle_SOA, int) Particle
fn C.Particle_SOA_free(&C.Particle_SOA)

fn main() {
	mut soa := C.Particle_SOA_new(0, 2)
	for i in 0 .. 5 {
		C.Particle_SOA_push(&soa, Particle{id: i * 10, name: 'p' + i.str()})
	}
	last := C.Particle_SOA_get(soa, 4)
	println(soa.len.str() + ':' + soa.cap.str() + ':' + last.id.str() + ':' + last.name)
	C.Particle_SOA_free(&soa)
	println(soa.len.str() + ':' + soa.cap.str())
}
"

// With three or more jobs, the type declaration block (which holds the SoA
// companion typedef and its `_new/_get/_set/_push/_pop/_free` definitions) is
// generated by a parallel task on a forked checker. That fork must see the
// `@[soa]` structs, or the companion is dropped and only the prototypes of the
// `fn C.` declarations remain. The C must not depend on the job count.
fn test_soa_companion_is_generated_once_for_every_job_count() {
	test_dir := os.join_path(os.vtmp_dir(), 'soa_companion_parallel_cgen_${os.getpid()}')
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	v_file := os.join_path(test_dir, 'main.v')
	os.write_file(v_file, soa_parallel_source) or { panic(err) }
	counts := ['1', '2', '4', '8']
	exe := generate_c_for_job_counts(v_file, counts, '4', [])
	mut serial_code := ''
	for jobs in counts {
		c_file := os.join_path(test_dir, 'main_${jobs}.c')
		code := os.read_file(c_file) or { panic(err) }
		assert code.count('typedef struct Particle_SOA {') == 1, 'VJOBS=${jobs}'
		for definition in ['Particle_SOA Particle_SOA_new(int len, int cap) {',
			'main__Particle Particle_SOA_get(Particle_SOA soa, int i) {',
			'void Particle_SOA_push(Particle_SOA* soa, main__Particle val) {',
			'void Particle_SOA_free(Particle_SOA* soa) {'] {
			assert code.count(definition) == 1, 'VJOBS=${jobs}: ${definition}'
		}
		if jobs == '1' {
			serial_code = code
		} else {
			assert code == serial_code, 'VJOBS=${jobs}: the C differs from VJOBS=1'
		}
	}
	ran := os.exec([exe])
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space().split_into_lines() == ['5:8:40:p4', '0:0']
}

fn test_generic_codegen_after_scoped_transform_with_two_workers() {
	root := os.join_path(os.vtmp_dir(), 'v_scoped_smartcast_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	previous_jobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '2', true)
	defer {
		if value := previous_jobs {
			os.setenv('VJOBS', value, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	fixture := os.join_path(@VEXEROOT, 'vlib/v/checker/tests/generic_type_inference.vv')
	mut executable := os.join_path(root, 'generic_tree')
	$if windows {
		executable += '.exe'
	}
	// Two workers exercise the scoped specialization path. Constant generation
	// subsequently queries the checker after that arena has been released.
	compiled := cmdexec.run_with_timeout(@VEXE, ['-nocache', '-o', executable, fixture], 120_000)
	assert compiled.exit_code == 0, compiled.output
	ran := cmdexec.run_with_timeout(executable, [], 30_000)
	assert ran.exit_code == 0, ran.output
	assert ran.output.contains('alibaba'), ran.output
	assert ran.output.contains('12'), ran.output
}

const lmsr_vexe = @VEXE

// Lowering a function that is one dense `match` appends more than its node count. The workers of a
// program once appended into fixed shares of the AST, sized by cost, and two such functions overflowed
// theirs: "array with the flag `.nogrow` cannot grow in size".
fn test_dense_matches_build_in_parallel() {
	pid := os.getpid()
	src := os.join_path(os.temp_dir(), 'v_large_match_shared_region_${pid}.v')
	out := os.join_path(os.temp_dir(), 'v_large_match_shared_region_program_${pid}')
	defer {
		os.rm(src) or {}
		os.rm(out) or {}
		os.rm(out + '.c') or {}
	}
	branch_count := 5000
	mut leaves := []string{cap: branch_count}
	mut names := []string{cap: branch_count}
	mut calls := []string{cap: branch_count}
	for i in 0 .. branch_count {
		leaves << 'fn leaf_${i}() {}'
		names << "\t\t${i} { 'leaf_${i}' }"
		calls << '\t\t${i} { leaf_${i}() }'
	}
	source := 'module main

${leaves.join('\n')}

fn leaf_name(index int) string {
\treturn match index {
${names.join('\n')}
\t\telse { "" }
\t}
}

fn call_leaf(index int) {
\tmatch index {
${calls.join('\n')}
\t\telse {}
\t}
}

fn main() {
\tcall_leaf(4999)
\tassert leaf_name(4999) == "leaf_4999"
\tassert leaf_name(${branch_count}) == ""
}
'
	os.write_file(src, source) or { panic(err) }
	compile := os.exec([lmsr_vexe, '-nocache', '-no-memory-limit', '-b', 'c', '-o', out, src])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

// The parallel transform of a `-building-v` build rewrites the children of
// source nodes in place, which the serial transform never does. A multi-type
// match arm transforms its body once per variant, so a body statement that
// reassigns the subject (which lifts the smartcast that otherwise blocks the
// in-place rewrite) must not keep the first variant's lowering for the others.
// An array append decides whether to clone its operand from the source
// operand, so lowering `(m[k] or { ... })` must not turn that paren into an
// addressable temp first.
const inplace_transform_program = 'module main

struct PtrT {
	base_type &Ty
}

struct OptT {
	pad       i64
	base_type &Ty
}

struct ResT {
	pad1      i64
	pad2      i64
	base_type &Ty
}

type Ty = PtrT | OptT | ResT | int

fn ty_reference(value Ty) &Ty {
	return &value
}

fn unwrap_stmt(t Ty) int {
	mut typ := t
	for {
		match typ {
			PtrT, OptT, ResT {
				typ = *typ.base_type
			}
			else {
				break
			}
		}
	}
	return if typ is int { typ } else { -1 }
}

fn unwrap_value(t Ty) int {
	mut typ := t
	layers := match typ {
		PtrT, OptT, ResT {
			typ = *typ.base_type
			1
		}
		else {
			0
		}
	}
	return if typ is int { typ * 10 + layers } else { -1 }
}

fn unwrap_return(t Ty) int {
	mut typ := t
	return match typ {
		PtrT, OptT, ResT {
			typ = *typ.base_type
			if typ is int { typ } else { -1 }
		}
		else {
			0
		}
	}
}

struct Local {
	name  string
	items []int
}

fn collect(m map[string]Local, names []string) []Local {
	mut out := []Local{}
	for name in names {
		out << (m[name] or { Local{} })
		out.prepend((m[name] or { Local{} }))
		out.insert(1, (m[name] or { Local{} }))
	}
	return out
}

fn main() {
	values := [Ty(PtrT{
		base_type: ty_reference(Ty(1))
	}), Ty(OptT{
		pad:       100
		base_type: ty_reference(Ty(2))
	}), Ty(ResT{
		pad1:      100
		pad2:      200
		base_type: ty_reference(Ty(3))
	})]
	for value in values {
		println("\${unwrap_stmt(value)} \${unwrap_value(value)} \${unwrap_return(value)}")
	}
	m := {
		"a": Local{
			name:  "x"
			items: [1, 2]
		}
	}
	println(collect(m, ["a", "b"]).len)
}
'

fn first_line_difference(expected string, actual string) string {
	expected_lines := expected.split_into_lines()
	actual_lines := actual.split_into_lines()
	for i, line in expected_lines {
		if i >= actual_lines.len || actual_lines[i] != line {
			got := if i < actual_lines.len { actual_lines[i] } else { '<end>' }
			return 'line ${i + 1}\n- ${line}\n+ ${got}'
		}
	}
	return 'line ${expected_lines.len + 1}\n+ ${actual_lines[expected_lines.len]}'
}

fn test_building_v_parallel_transform_lowers_like_the_serial_one() {
	root := os.join_path(os.vtmp_dir(), 'v_building_v_inplace_transform_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, inplace_transform_program)!
	counts := ['1', '2', '8']
	executable := generate_c_for_job_counts(source, counts, '2', ['-building-v'])
	mut serial := ''
	for jobs in counts {
		c_file := os.join_path(root, 'main_${jobs}.c')
		code := os.read_file(c_file)!
		if serial.len == 0 {
			serial = code
			continue
		}
		if code != serial {
			assert false, 'VJOBS=${jobs} generated different C than VJOBS=1: ${first_line_difference(serial, code)}'
		}
	}
	ran := cmdexec.run_with_timeout(executable, [], 30_000)
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space().split_into_lines() == ['1 11 1', '2 21 2', '3 31 3', '6']
}

// Every worker rewrites the call to a generic function in its own copy of a field default.
// The first one took the resolved name of the call from the others. They then found the
// `signal` of libc, and gave its parameter types to the arguments.
fn test_workers_share_a_field_default_that_calls_a_generic_function() {
	root := os.join_path(os.vtmp_dir(), 'generic_call_in_field_default_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'sig'))!
	os.mkdir_all(os.join_path(root, 'store'))!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'field_default' }\n")!
	os.write_file(os.join_path(root, 'sig', 'sig.v'), 'module sig

@[heap]
pub struct Signal[T] {
	val T
}

pub fn signal[T](v T) &Signal[T] {
	return &Signal[T]{
		val: v
	}
}

pub fn (s &Signal[T]) get() T {
	return s.val
}
')!
	os.write_file(os.join_path(root, 'store', 'store.v'), 'module store

pub struct Post {
pub:
	id int
}

pub fn posts() []Post {
	return [Post{1}, Post{2}]
}
')!
	os.write_file(os.join_path(root, 'lists.v'), 'module main

import store
import sig { Signal, signal }

struct Lists {
	posts &Signal[[]store.Post] = signal(store.posts())
}
')!
	mut source := 'module main\n'
	for i in 0 .. 8 {
		source += '
fn last_${i}() int {
	lists := Lists{}
	return lists.posts.get().last().id + ${i}
}
'
	}
	source += '
fn main() {
	println([${[]string{len: 8, init: 'last_${index}()'}.join(', ')}])
}
'
	os.write_file(os.join_path(root, 'main.v'), source)!
	program := os.join_path(root, 'main' + $if windows { '.exe' } $else { '' })
	for jobs in ['1', '3', '6'] {
		env := {
			'VJOBS': jobs
		}
		built := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-o', program, root], '', env)
		assert built.exit_code == 0, 'VJOBS=${jobs}: ${built.output}'
		ran := cmdexec.run(program, [])
		assert ran.exit_code == 0, 'VJOBS=${jobs}: ${ran.output}'
		assert ran.output.trim_space() == '[2, 3, 4, 5, 6, 7, 8, 9]', 'VJOBS=${jobs}: ${ran.output}'
	}
}
