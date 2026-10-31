module fastc

import os
import time
import v.cmdexec
import v.pref

// fastc_program_output translates `source` (a `module main` program) with the
// selfhost FastC path, compiles the C with `cc` and returns what the program
// printed to stdout and stderr, merged.
fn fastc_program_output(name string, source string) string {
	return fastc_program_output_files(name, {
		'main.v': source
	})
}

// fastc_program_output_files is `fastc_program_output` for a program made of
// several files; `files` maps paths relative to the program root (such as
// `mymod/mymod.v` for an imported module) to their source.
fn fastc_program_output_files(name string, files map[string]string) string {
	root := os.join_path(os.vtmp_dir(), 'fastc_${name}_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	program := build_fastc_output_program(root, files)
	run := cmdexec.run_in_merged(program, [], root)
	assert run.exit_code == 0, run.output
	return run.output
}

fn build_fastc_output_program(root string, files map[string]string) string {
	os.mkdir_all(root) or { panic(err) }
	for rel_path, source in files {
		path := os.join_path(root, rel_path)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, source) or { panic(err) }
	}
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	prefs.exclude = [os.join_path(@VEXEROOT, 'vlib/builtin/backtraces_nix.c.v')]
	c_source := generate_files([root], prefs) or { panic(err) }
	c_file := os.join_path(root, 'main.c')
	program := os.join_path(root, 'program')
	os.write_file(c_file, c_source) or { panic(err) }
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-w', '-o', program, c_file, '-lm'])
	assert build.exit_code == 0, build.output
	return program
}

const fastc_output_batch_root = os.join_path(os.vtmp_dir(),
	'fastc_output_batch_${os.getpid()}_${time.now().unix_nano()}')

// These probes only print values computed from local state.
const fastc_combined_output_cases = ['typeof_name', 'inline_map', 'enum_power',
	'generic_struct_operators', 'pointer_embed_defaults', 'mixed_sign_comparison', 'mixed_sign_bitwise',
	'struct_field_default_attribute', 'numeric_promotion', 'power_expression', 'escaped_dollar']

const fastc_output_marker = '__fastc_output_case__:'

fn testsuite_end() {
	os.rmdir_all(fastc_output_batch_root) or {}
}

fn fastc_output_batch_program() string {
	program := os.join_path(fastc_output_batch_root, 'program')
	if os.is_executable(program) {
		return program
	}
	cases := {
		'typeof_name':              fastc_output_typeof_name_source
		'eprint':                   fastc_output_eprint_source
		'inline_map':               fastc_output_inline_map_source
		'wide_collection_strings':  fastc_output_wide_collection_strings_source
		'enum_power':               fastc_output_enum_power_source
		'generic_struct_operators': fastc_output_generic_struct_operators_source
		// The explicit main.Payload reference must stay in the entry module.
		'pointer_embed_defaults':   $embed_file('testdata/hosted_runtime/pointer_embed_defaults.vv').to_string()
		'spawn_append':             $embed_file('testdata/hosted_runtime/spawn_append.vv').to_string()
		'main_libc_names':          $embed_file('testdata/shared_hosted/main_libc_names.vv').to_string()
		'spawn_detach':             $embed_file('testdata/hosted_runtime/spawn_detach.vv').to_string()
	}
	mut files := map[string]string{}
	mut calls := map[string]string{}
	mut dispatch := 'module main\nfn C.getenv(&char) &char\nfn main() {\n'
	dispatch += 'selected := unsafe { C.getenv(c"FASTC_OUTPUT_CASE") }\n'
	dispatch += 'if selected == unsafe { nil } { panic("missing FastC output case") }\n'
	dispatch += 'match unsafe { cstring_to_vstring(selected) } {\n'
	for name, source in cases {
		if name == 'wide_collection_strings' && sizeof(voidptr) != 8 {
			continue
		}
		files['${name}.v'] = source.replace_once('\nfn main() {', '\nfn probe_${name}() {')
		calls[name] = 'probe_${name}()'
	}
	hosted_cases := {
		'mixed_sign_comparison':          $embed_file('testdata/hosted_runtime/mixed_sign_comparison.vv').to_string()
		'mixed_sign_bitwise':             $embed_file('testdata/hosted_runtime/mixed_sign_bitwise.vv').to_string()
		'struct_field_default_attribute': $embed_file('testdata/hosted_runtime/struct_field_default_attribute.vv').to_string()
		'numeric_promotion':              $embed_file('testdata/hosted_runtime/numeric_promotion.vv').to_string()
		'power_expression':               $embed_file('testdata/hosted_runtime/power_expression.vv').to_string()
		'escaped_dollar':                 $embed_file('testdata/hosted_runtime/escaped_dollar.vv').to_string()
	}
	mut imports := []string{cap: hosted_cases.len}
	for name, fixture in hosted_cases {
		probe := 'probe_${name}'
		files['${probe}/probe.v'] = fixture.replace_once('module main\n', 'module ${probe}\n')
			.replace_once('\nfn main() {', '\npub fn exercise() {')
		imports << 'import ${probe}'
		calls[name] = '${probe}.exercise()'
	}
	for name, call in calls {
		dispatch += '"${name}" { ${call} }\n'
	}
	dispatch += '"all_local_probes" {\n'
	for name in fastc_combined_output_cases {
		call := calls[name] or { panic('missing FastC output probe ${name}') }
		dispatch += 'println("${fastc_output_marker}${name}")\n${call}\n'
	}
	dispatch += 'println("${fastc_output_marker}end")\n}\n'
	files['hits.h'] = $embed_file('testdata/hosted_runtime/spawn_hits.h').to_string()
	dispatch += 'else { panic("unknown FastC output case") }\n}\n}\n'
	files['main.v'] = dispatch.replace_once('module main\n', 'module main\n${imports.join('\n')}\n')
	return build_fastc_output_program(fastc_output_batch_root, files)
}

fn fastc_shared_program_output(name string) string {
	program := fastc_output_batch_program()
	if os.getenv('VTEST_ONLY_FN') == '' {
		index := fastc_combined_output_cases.index(name)
		if index >= 0 {
			return fastc_combined_program_output(program, index)
		}
	}
	return run_fastc_output_program(program, name)
}

fn fastc_combined_program_output(program string, index int) string {
	output_path := os.join_path(fastc_output_batch_root, 'local_probes.out')
	if !os.is_file(output_path) {
		output := run_fastc_output_program(program, 'all_local_probes')
		assert output.starts_with('${fastc_output_marker}${fastc_combined_output_cases[0]}\n'), output
		assert output.ends_with('${fastc_output_marker}end\n'), output
		os.write_file(output_path, output) or { panic(err) }
	}
	output := os.read_file(output_path) or { panic(err) }
	name := fastc_combined_output_cases[index]
	begin_marker := '${fastc_output_marker}${name}\n'
	begin := output.index(begin_marker) or {
		panic('missing output for ${name}: ${output}')
	}
	next := fastc_combined_output_cases[index + 1] or { 'end' }
	start := begin + begin_marker.len
	end := output.index_after('${fastc_output_marker}${next}\n', start) or {
		panic('missing end of output for ${name}: ${output}')
	}
	return output[start..end]
}

fn run_fastc_output_program(program string, name string) string {
	run := cmdexec.run_in_merged_with_env(program, [], fastc_output_batch_root, {
		'FASTC_OUTPUT_CASE': name
	})
	assert run.exit_code == 0, run.output
	return run.output
}

// `typeof(x).name` spells types the way V does (`[]int`, `&Point`,
// `strings.Builder`, `[3]int`), and literal expressions as cgen does:
// `int literal` for integer ones, `f64` for float ones.
fn test_fastc_typeof_name_spells_types_like_v() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('typeof_name')
	expected := [
		'int literal',
		'int literal',
		'int literal',
		'int literal',
		'f64',
		'f64',
		'int literal',
		'rune',
		'[]int',
		'map[string]int',
		'Point',
		'&Point',
		'strings.Builder',
		'[3]int',
		'[]&Point',
		'map[string][]Point',
		'[2][3]u8',
		'',
	].join('\n')
	assert output == expected, output
}

const fastc_output_typeof_name_source = 'module main

import strings

fn main() {
	println(typeof(5).name)
	println(typeof(-5).name)
	println(typeof(2 + 3).name)
	println(typeof(-2 * 3).name)
	println(typeof(1.5).name)
	println(typeof(1.5 * 2).name)
	println(typeof(2 ** 3).name)
	println(typeof(`a`).name)
	a := [1, 2]
	println(typeof(a).name)
	m := {
		"a": 1
	}
	println(typeof(m).name)
	p := Point{1}
	println(typeof(p).name)
	pp := &p
	println(typeof(pp).name)
	b := strings.new_builder(1)
	println(typeof(b).name)
	f := [3]int{}
	println(typeof(f).name)
	ps := []&Point{}
	println(typeof(ps).name)
	mm := map[string][]Point{}
	println(typeof(mm).name)
	ff := [2][3]u8{}
	println(typeof(ff).name)
}
'

const fastc_output_eprint_source = 'module main

enum Color {
	red
	green
}

struct Point {
	x int
}

fn main() {
	eprintln(5)
	eprintln(1.5)
	eprint(true)
	eprintln("")
	eprintln([1, 2])
	eprintln(Point{3})
	eprintln(Color.green)
	eprint(Color.red)
	eprintln("")
	println("stdout")
}
'

// `eprint`/`eprintln` print any value, as `print`/`println` do, to stderr.
fn test_fastc_eprint_prints_non_strings_to_stderr() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('eprint')
	expected := [
		'5',
		'1.5',
		'true',
		'[1, 2]',
		'Point{',
		'    x: 3',
		'}',
		'green',
		'red',
		'stdout',
		'',
	].join('\n')
	assert output == expected, output
}

const fastc_output_inline_map_source = 'module main

fn count(m map[string]int) int {
	return m.len
}

fn main() {
	println({"k": 1})
	println({"a": "x", "b": "y"})
	print({1: 2.5})
	println("")
	println(count({"a": 1, "b": 2}))
	maps := [{"a": 1}, {"b": 2}]
	println(maps)
}
'

// An inline map literal has the type of its first entry, so `println` prints it
// and an array literal of maps is typed as V types it.
fn test_fastc_println_prints_inline_map_literals() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('inline_map')
	expected := [
		"{'k': 1}",
		"{'a': 'x', 'b': 'y'}",
		'{1: 2.5}',
		'2',
		"[{'a': 1}, {'b': 2}]",
		'',
	].join('\n')
	assert output == expected, output
}

const fastc_output_wide_collection_strings_source = 'module main
fn main() {
    positive := int(4294967297)
    negative := -positive
    println({positive: negative})
    println({"wide": positive})
    println([positive, negative])
    println([positive, negative]!)
    println([uint(4294967297)])
    println([uint(4294967297)]!)
    fixed := [positive, negative]!
    println("\${fixed}")
}
'

fn test_fastc_collection_strings_preserve_platform_integer_storage() {
	$if !macos && !linux {
		return
	}
	if sizeof(voidptr) != 8 {
		return
	}
	output := fastc_shared_program_output('wide_collection_strings')
	expected := ['{4294967297: -4294967297}', "{'wide': 4294967297}", '[4294967297, -4294967297]',
		'[4294967297, -4294967297]', '[4294967297]', '[4294967297]', '[4294967297, -4294967297]',
		''].join('\n')
	assert output == expected, output
}

const fastc_output_enum_power_source = 'module main

enum Flag {
	a = 2 ** 3
	b
	c = 2 ** 2 ** 2
	d = 1 + 2 ** 4
	f = (2 ** 2) ** 3
}

fn main() {
	println(int(Flag.a))
	println(int(Flag.b))
	println(int(Flag.c))
	println(int(Flag.d))
	println(int(Flag.f))
	println(Flag.d)
}
'

// Enum discriminants that use `**` on integer literals are folded to constants,
// grouping to the right as the C backend does.
fn test_fastc_enum_discriminants_fold_integer_powers() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('enum_power')
	expected := ['8', '9', '16', '17', '64', 'd', ''].join('\n')
	assert output == expected, output
}

// The default `str()` keeps the module of a non-main struct (`mymod.Pt{`) and
// indents nested structs, arrays of structs and sum types like cgen does.
fn test_fastc_default_struct_str_keeps_module_and_indents_nested_values() {
	$if !macos && !linux {
		return
	}
	output := fastc_program_output_files('default_struct_str', {
		'main.v':        "module main

import mymod

struct Point {
	x int
	y int
}

struct Outer {
	p    Point
	name string
	arr  []Point
	mp   mymod.Pt
}

struct Deep {
	o Outer
}

type Val = int | Point

struct Holder {
	v Val
}

fn main() {
	println(mymod.Pt{1})
	println(mymod.Wrap{mymod.Pt{2}, [mymod.Pt{3}], 'w'})
	o := Outer{Point{1, 2}, 'n', [Point{3, 4}], mymod.Pt{7}}
	println(o)
	println(Deep{o})
	println(Holder{Val(Point{8, 9})})
	println('\${o.p}')
}
"
		'mymod/mymod.v': 'module mymod

pub struct Pt {
pub:
	x int
}

pub struct Wrap {
pub:
	p    Pt
	pts  []Pt
	name string
}
'
	})
	expected := [
		'mymod.Pt{',
		'    x: 1',
		'}',
		'mymod.Wrap{',
		'    p: mymod.Pt{',
		'        x: 2',
		'    }',
		'    pts: [mymod.Pt{',
		'        x: 3',
		'    }]',
		"    name: 'w'",
		'}',
		'Outer{',
		'    p: Point{',
		'        x: 1',
		'        y: 2',
		'    }',
		"    name: 'n'",
		'    arr: [Point{',
		'        x: 3',
		'        y: 4',
		'    }]',
		'    mp: mymod.Pt{',
		'        x: 7',
		'    }',
		'}',
		'Deep{',
		'    o: Outer{',
		'        p: Point{',
		'            x: 1',
		'            y: 2',
		'        }',
		"        name: 'n'",
		'        arr: [Point{',
		'            x: 3',
		'            y: 4',
		'        }]',
		'        mp: mymod.Pt{',
		'            x: 7',
		'        }',
		'    }',
		'}',
		'Holder{',
		'    v: Val(Point{',
		'        x: 8',
		'        y: 9',
		'    })',
		'}',
		'Point{',
		'    x: 1',
		'    y: 2',
		'}',
		'',
	].join('\n')
	assert output == expected, output
}

@[unsafe]
fn test_fastc_prints_pointers_and_options_like_cgen() {
	$if !macos && !linux {
		return
	}
	output := fastc_program_output('pointers_and_options', "struct Point {
	x int
	y int
}

enum Color {
	red
	green
}

struct Named {
	n int
}

fn (n Named) str() string {
	return 'N\${n.n}'
}

struct Holder {
	p  &Point
	np &Point
	nm &Named
	pc &Color
	pi &int
	op ?Point
	on ?int
	os ?string
}

fn show(mut p Point) {
	println(p)
	println('\${p}')
}

fn main() {
	p := &Point{1, 2}
	println(p)
	println('a \${p} b')
	nm := &Named{7}
	println(nm)
	println('\${nm}')
	a0 := [1, 2]
	arr := &a0
	println(arr)
	m := {
		'a': 1
	}
	mp := &m
	println('\${mp}')
	c := Color.green
	pc := &c
	println(pc)
	println('\${pc}')
	np := &Point(unsafe { nil })
	println(np)
	o := ?int(5)
	println(o)
	on := ?int(none)
	println('\${on}')
	op := ?Point(Point{3, 4})
	println(op)
	s := ?string('hi')
	println('\${s}')
	n := 7
	h := Holder{
		p:  p
		np: unsafe { nil }
		nm: nm
		pc: pc
		pi: &n
		op: Point{3, 4}
		os: 'x'
	}
	println(h)
	mut q := Point{5, 6}
	show(mut q)
}
")
	expected := [
		'&Point{',
		'    x: 1',
		'    y: 2',
		'}',
		'a &Point{',
		'    x: 1',
		'    y: 2',
		'} b',
		'&N7',
		'&N7',
		'&[1, 2]',
		"&{'a': 1}",
		'green',
		'green',
		'&nil',
		'Option(5)',
		'Option(none)',
		'Option(Point{',
		'    x: 3',
		'    y: 4',
		'})',
		"Option('hi')",
		'Holder{',
		'    p: &Point{',
		'        x: 1',
		'        y: 2',
		'    }',
		'    np: &nil',
		'    nm: &N7',
		'    pc: &green',
		'    pi: &7',
		'    op: Option(Point{',
		'        x: 3',
		'        y: 4',
		'    })',
		'    on: Option(none)',
		"    os: Option('x')",
		'}',
		'Point{',
		'    x: 5',
		'    y: 6',
		'}',
		'Point{',
		'    x: 5',
		'    y: 6',
		'}',
		'',
	].join('\n')
	assert output == expected, output
}

const fastc_output_generic_struct_operators_source = 'module main

struct Gen[T] {
	v T
}

fn (a Gen[T]) + (b Gen[T]) Gen[T] {
	return Gen[T]{a.v + b.v}
}

fn (a Gen[T]) * (b Gen[T]) Gen[T] {
	return Gen[T]{a.v * b.v}
}

fn (a Gen[T]) ** (b Gen[T]) Gen[T] {
	return Gen[T]{a.v ** b.v}
}

fn (a Gen[T]) - (b Gen[T]) Gen[T] {
	return Gen[T]{
		v: a.v - b.v
	}
}

fn (a Gen[T]) == (b Gen[T]) bool {
	return a.v == b.v
}

fn (a Gen[T]) < (b Gen[T]) bool {
	return a.v < b.v
}

fn (mut a Gen[T]) bump(by T) {
	a.v += by
}

fn (a Gen[T]) twice() Gen[T] {
	mut r := Gen[T]{}
	r = a + a
	return r
}

struct Pair[K, V] {
	k K
	v V
}

fn (a Pair[K, V]) + (b Pair[K, V]) Pair[K, V] {
	return Pair[K, V]{a.k + b.k, a.v + b.v}
}

fn main() {
	x := Gen[int]{3} + Gen[int]{3}
	println(x.v)
	g1 := Gen[int]{4}
	g := g1 + g1
	println(g.v)
	h := g1 * g1 + g1
	println(h.v)
	f := Gen[f64]{1.5} + Gen[f64]{2.0}
	println(f.v)
	mut m := Gen[int]{1}
	m += g1
	println(m.v)
	println(g1 == Gen[int]{4})
	println(g1 != g)
	println(g1 < g)
	println(g1 > g)
	p := Gen[int]{2} ** Gen[int]{10}
	println(p.v)
	mut q := Gen[f64]{1.5} ** Gen[f64]{2.0}
	q **= Gen[f64]{2.0}
	println(q.v)
	d := Gen[int]{9} - Gen[int]{4}
	println(d.v)
	mut b := Gen[int]{1}
	b.bump(41)
	println(b.twice().v)
	pr := Pair[int, string]{1, "a"} + Pair[int, string]{2, "b"}
	println(pr.k)
	println(pr.v)
}
'

// Operator methods of generic structs (`fn (a Gen[T]) + (b Gen[T]) Gen[T]`)
// and methods that build their own struct (`Gen[T]{...}`) are monomorphized
// like other generic methods, so `Gen[int]{3} + Gen[int]{3}` compiles.
fn test_fastc_monomorphizes_generic_struct_operators() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('generic_struct_operators')
	expected := ['6', '8', '20', '3.5', '5', 'true', 'true', 'true', 'false', '1024', '5.0625',
		'5', '84', '3', 'ab', ''].join('\n')
	assert output == expected, output
}

// A comparison of a signed and an unsigned integer compares their values, as cgen does,
// rather than converting the signed operand to unsigned as plain C would. Casts and calls
// as operands render specially, which must not skip that lowering.
fn test_fastc_mixed_sign_comparisons_compare_values() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('mixed_sign_comparison')
	assert output.trim_space().split_into_lines() == ['true'].repeat(11), output
}

// V's bitwise operators bind tighter than comparisons, so a comparison with a bitwise
// operand is composed on its own; a signed and an unsigned operand still compare by value.
fn test_fastc_mixed_sign_comparisons_with_bitwise_operands_compare_values() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('mixed_sign_bitwise')
	assert output.trim_space().split_into_lines() == ['true', 'true', 'true', 'true', 'true', 'false',
		'true', 'true', 'true', 'true', 'true'], output
}

// A struct field may combine a default value and an attribute, in either order.
fn test_fastc_struct_field_accepts_default_and_attribute() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('struct_field_default_attribute')
	assert output.trim_space() == 'ok'
}

// Promoted fields copy pointer embeds before applying overrides to shared defaults.
fn test_fastc_pointer_embeds_preserve_defaults_and_copy_on_override() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('pointer_embed_defaults')
	assert output.trim_space() == 'ok', output
}

// Mixed numeric operands are promoted as the checker promotes them: the operand
// that the other widens to wins (`u8 * int` is `int`, `int * i64` is `i64`),
// otherwise the left one does; an integer literal adopts the other operand's
// type unless it does not fit a narrow one; `f32` stays `f32` unless the other
// operand is `f64`. A prefix `&` addresses only its own operand, so
// `&u8(raw) + step` steps over `u8`s.
fn test_fastc_mixed_numeric_operands_are_promoted_like_the_checker() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('numeric_promotion')
	expected := [
		'20000',
		'int',
		'i64',
		'u16',
		'u16',
		'i8',
		'u8',
		'int',
		'44',
		'20000',
		'f32',
		'f32',
		'f32',
		'f64',
		'i8',
		'-2',
		'98',
		'',
	].join('\n')
	assert output == expected, output
}

// `a ** b` is lowered as in the C backend: an integer power by squaring with V's
// results for negative exponents and the result wrapped to the operands' type, a
// float power through `pow`. `**` groups to the right, binds tighter than `*`,
// and a prefix minus applies to its result. A power of integer literals stays a
// constant, so it can size a fixed array, and `**=` updates its target once.
// `**p` dereferences twice.
fn test_fastc_power_expressions_and_assignments() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('power_expression')
	expected := [
		'9',
		'512',
		'-9',
		'13',
		'64',
		'0',
		'1',
		'-1',
		'0',
		'-128',
		'12157665459056928801',
		'1.4142135623730951',
		'2.25',
		'1024',
		'2.25',
		'4',
		'27',
		'[9, 8]',
		'27 9',
		'27',
		'1.4142135623730951',
		'9 3.0 [2, 9]',
		'25',
		'3',
		'',
	].join('\n')
	assert output == expected, output
}

// V escapes `$` as `\$` to keep it out of an interpolation. C has no `\$` escape (TinyCC
// and clang warn about an unknown escape sequence), so the C literal holds a plain `$`.
fn test_fastc_escaped_dollar_is_a_plain_dollar_in_c() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('escaped_dollar')
	c_source := os.read_file(os.join_path(fastc_output_batch_root, 'main.c')) or { panic(err) }
	assert c_source.contains(r'_S("cost: $5")'), 'plain dollar literal'
	assert c_source.contains(r'_S("x${y}")'), 'dollar before a brace'
	assert c_source.contains(r'_S(" $price ${price}")'), 'dollars in an interpolation segment'
	assert !c_source.contains(r'\$'), r'C has no `\$` escape'
	assert output.trim_space() == r'cost: $5', output
}

// A spawn appended to a thread array (`threads << spawn f(arg)`) whose argument renders as
// a statement expression with a loop (`.map(...)`, `.filter(...)`, `[]T{len: n, init: ...}`,
// `[]Struct{len: n}` with field defaults) is re-rendered from its tokens by the append path.
// The spawn must still render as the call, not as an empty `()` element.
fn test_fastc_spawn_with_statement_expression_argument_appended_to_thread_array() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('spawn_append')
	c_source := os.read_file(os.join_path(fastc_output_batch_root, 'main.c')) or { panic(err) }
	assert !c_source.contains(' = ();'), 'a spawn rendered as an empty expression'
	assert output.trim_space() == 'ok', output
}

// A fire-and-forget `spawn f()` statement discards the handle, so the thread is detached.
// The spawn stays in g.last_expression as one atom (for the append path above), so the
// statement must still be told apart from other thread-typed values.
fn test_fastc_spawn_statement_detaches_the_thread() {
	$if !macos && !linux {
		return
	}
	output := fastc_shared_program_output('spawn_detach')
	c_source := os.read_file(os.join_path(fastc_output_batch_root, 'main.c')) or { panic(err) }
	detach := c_source.all_after('check_detach(void) {').all_before('\n}')
	assert detach.count('pthread_detach(') >= 3, detach
	assert output.trim_space() == 'ok', output
}

// A main-module function can have the name of any libc function that FastC's
// prelude headers declare (`sleep`, `time`, `remove`; on macOS also `bind` and
// `accept`), not only one of naming.c_name's libc collisions. Main-module
// functions are named `main__<name>`, so none of them redeclares a libc
// function. A constant of the same name as a function keeps its value, and calls,
// function values, generic instances, spawned calls and module init still reach
// the function.
fn test_fastc_main_module_functions_named_like_libc_functions() {
	$if macos || linux {
		output := fastc_shared_program_output('main_libc_names')
		assert output == 'init\n42\n8\n101\nnow\nx!\n2\n42\n40\n42\n10\n102\n', output
	}
}
