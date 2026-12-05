module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_narrowed_payload_root = os.join_path(os.vtmp_dir(),
	'fastc_narrowed_payload_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_narrowed_payload_root) or {}
}

fn fastc_narrowed_payload_program() !string {
	root := fastc_narrowed_payload_root
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	cases := {
		'enum_smartcast_comparison':   fastc_narrowed_enum_smartcast_comparison_source
		'guard_copy':                  fastc_narrowed_guard_copy_source
		'member_smartcast_assignment': fastc_narrowed_member_smartcast_assignment_source
		'member_smartcast_value':      fastc_narrowed_member_smartcast_value_source
		'negated_propagation':         fastc_narrowed_negated_propagation_source
		'option_payload_type':         fastc_narrowed_option_payload_type_source
	}
	mut imports := []string{cap: cases.len}
	mut branches := []string{cap: cases.len}
	for name, fixture in cases {
		// Isolate the probe's declarations, including types with the same name.
		probe := 'probe_${name}'
		probe_dir := os.join_path(root, probe)
		os.mkdir_all(probe_dir)!
		assert fixture.starts_with('module main\n') && fixture.contains('\nfn main() {'), name
		source := fixture.replace_once('module main\n', 'module ${probe}\n').replace_once('\nfn main() {',
			'\npub fn exercise() {')
		os.write_file(os.join_path(probe_dir, '${probe}.v'), source)!
		imports << 'import ${probe}'
		branches << '"${name}" { ${probe}.exercise() }'
	}
	source := 'module main
${imports.join('\n')}

fn C.getenv(&char) &char

fn main() {
    selected := unsafe { C.getenv(c"FASTC_NARROWED_PAYLOAD_CASE") }
    if selected == unsafe { nil } { panic("missing FastC payload probe") }
    match unsafe { cstring_to_vstring(selected) } {
        ${branches.join('\n')}
        else { panic("unknown FastC payload probe") }
    }
}
'
	os.write_file(os.join_path(root, 'main.v'), source)!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	prefs.exclude = [os.join_path(@VEXEROOT, 'vlib/builtin/backtraces_nix.c.v')]
	c_source := generate_files([root], prefs)!
	c_file := os.join_path(root, 'main.c')
	os.write_file(c_file, c_source)!
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-w', '-o', program, c_file])
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_narrowed_payload_case(name string) os.Result {
	program := fastc_narrowed_payload_program() or { panic(err) }
	// Each probe starts with fresh runtime state.
	return cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_NARROWED_PAYLOAD_CASE': name
	})
}

const fastc_narrowed_enum_smartcast_comparison_source = 'module main

enum Kind {
	one
	two
}

type Value = Kind | int

fn is_one(value Value) bool {
	return value is Kind && value == .one
}

fn is_two(value Value) bool {
	return value is Kind && .two == value
}

fn is_not_one(value Value) bool {
	if value is Kind {
		return value != .one
	}
	return false
}

fn bump(mut k Kind) bool {
	if k == .one {
		k = .two
		return true
	}
	return false
}

fn main() {
	assert is_one(Value(Kind.one))
	assert !is_one(Value(Kind.two))
	assert !is_one(Value(0))
	assert is_two(Value(Kind.two))
	assert !is_two(Value(Kind.one))
	assert is_not_one(Value(Kind.two))
	assert !is_not_one(Value(Kind.one))
	mut k := Kind.one
	assert bump(mut k)
	assert k == .two
	assert !bump(mut k)
	println("ok")
}
'

// A sum type subject narrowed to an enum variant (`value is Kind && value == .one`) is a
// pointer to its payload in C; an enum shorthand comparison must compare the value it
// points to, not the pointer.
fn test_fastc_narrowed_enum_variant_compares_its_value() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_narrowed_payload_case('enum_smartcast_comparison')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const fastc_narrowed_guard_copy_source = r'module main

struct Leaf { value int }
struct Link { next &Item }
type Item = Leaf | Link
type Scalar = int | string

fn follow(value Item, enabled bool) int {
	if value !is Link || !enabled { return -1 }
	original := value
	assert original is Link
	mut current := value
	mut depth := 0
	for current is Link {
		depth++
		current = *current.next
	}
	if current is Leaf { return depth + current.value }
	return -2
}

fn follow_mut(mut value Item) int {
	if value !is Link { return -1 }
	if value !is Link { return -2 }
	mut current := value
	mut depth := 0
	for current is Link {
		depth++
		current = *current.next
	}
	assert value is Link
	if current is Leaf { return depth + current.value }
	return -3
}

fn positive(value Scalar) int {
	if value is int {
		mut local := value
		local += 1
		if value !is int { return -1 }
		mut after := value
		after += 2
		return local + after
	}
	return -2
}

fn main() {
	leaf := Item(Leaf{value: 40})
	inner := Item(Link{next: &leaf})
	outer := Item(Link{next: &inner})
	assert follow(outer, true) == 42
	assert follow(inner, true) == 41
	assert follow(leaf, true) == -1
	assert follow(outer, false) == -1
	assert outer is Link
	mut mutable_outer := outer
	assert follow_mut(mut mutable_outer) == 42
	assert mutable_outer is Link
	assert positive(Scalar(10)) == 23
	assert positive(Scalar("other")) == -2
	println("guard copies work")
}
'

fn test_fastc_copies_after_terminal_guards_keep_the_boxed_type() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_narrowed_payload_case('guard_copy')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'guard copies work', run.output
}

const fastc_narrowed_member_smartcast_assignment_source = r'module main

type Val = int | string

struct Foo {
	x int
}

struct Inner {
mut:
	w Val
}

type Any = Foo | int

type Node = Inner | int

struct Box {
mut:
	v Val
	a Any
	n Node
}

fn set(mut b Box) {
	if mut b.v is int {
		b.v = -1
	}
}

fn set_string(mut b Box) {
	if mut b.v is int {
		b.v = "x"
	}
}

fn set_struct(mut b Box) {
	if mut b.a is Foo {
		b.a = Foo{
			x: b.a.x + 10
		}
	}
}

fn match_set(mut b Box) {
	match mut b.v {
		int {
			b.v = b.v * 10
		}
		string {
			b.v = b.v.len
		}
	}
}

fn nested_set(mut b Box) {
	if mut b.n is Inner {
		if b.n.w is int {
			b.n.w = b.n.w + 1
		}
	}
}

fn expr_set(mut b Box) int {
	return if mut b.v is int {
		b.v = 42
		1
	} else {
		0
	}
}

fn count_up(mut b Box) int {
	mut n := 0
	for b.v is int && b.v < 5 {
		n++
		b.v = b.v + 1
	}
	return n
}

fn show(b Box) string {
	v := match b.v {
		int { "int ${b.v}" }
		string { "string ${b.v}" }
	}
	a := match b.a {
		Foo { "Foo ${b.a.x}" }
		int { "int ${b.a}" }
	}
	w := match b.n {
		Inner {
			match b.n.w {
				int { "w ${b.n.w}" }
				string { "w ${b.n.w}" }
			}
		}
		int {
			"n ${b.n}"
		}
	}
	return v + " " + a + " " + w
}

fn main() {
	mut b := Box{
		v: 3
		a: Foo{
			x: 1
		}
		n: Inner{
			w: 5
		}
	}
	snapshot := b
	set(mut b)
	set_struct(mut b)
	nested_set(mut b)
	println(show(b))
	println(show(snapshot))
	set_string(mut b)
	println(show(b))
	match_set(mut b)
	println(show(b))
	match_set(mut b)
	println(show(b))
	println(expr_set(mut b))
	println(show(b))
	b.v = 1
	println(count_up(mut b))
	println(show(b))
}
'

// An assignment to a member narrowed by `is` or `match` (`if mut b.v is int { b.v = -1 }`)
// stores a new boxed value in the member, as cgen does. It used to reassign the C temporary
// that points at the old payload, so the member kept its value.
fn test_fastc_assignments_to_narrowed_members_store_in_the_member() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_narrowed_payload_case('member_smartcast_assignment')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['int -1 Foo 11 w 6', 'int 3 Foo 1 w 6',
		'string x Foo 11 w 6', 'int 1 Foo 11 w 6', 'int 10 Foo 11 w 6', '1', 'int 42 Foo 11 w 6',
		'4', 'int 5 Foo 11 w 6'], run.output
}

const fastc_narrowed_member_smartcast_value_source = r'module main

enum Kind {
	one
	two
}

type Val = Kind | f64 | i64 | int | string | u8

struct Box {
	v Val
}

fn if_stmt(b Box) int {
	if b.v is int {
		return b.v + 4
	}
	return 0
}

fn if_expr(b Box) int {
	return if b.v is int { b.v * 2 } else { 0 }
}

fn conjunction(b Box) bool {
	return b.v is int && b.v + 1 > 3
}

fn if_conjunction(b Box) int {
	if b.v is int && b.v - 1 > 1 {
		return b.v - 1
	}
	return 0
}

fn match_stmt(b Box) int {
	match b.v {
		int {
			return b.v + 100
		}
		f64 {
			return int(b.v * 2)
		}
		u8, i64 {
			return int(b.v) + 50
		}
		else {}
	}
	return 0
}

fn match_expr(b Box) int {
	return match b.v {
		int { b.v + 1000 }
		u8 { int(b.v) + 1 }
		else { 0 }
	}
}

fn copied(b Box) int {
	if b.v is int {
		mut y := b.v
		y += 2
		y++
		return y + b.v
	}
	return 0
}

fn float_sum(b Box) f64 {
	if b.v is f64 {
		return b.v + 0.5
	}
	return 0
}

fn enum_value(b Box) int {
	if b.v is Kind {
		k := b.v
		if k == .two {
			return 2
		}
		return 1
	}
	return 0
}

fn string_len(b Box) int {
	if b.v is string {
		return b.v.len + 1
	}
	return 0
}

fn interpolated(b Box) string {
	if b.v is int {
		return "v=${b.v + 1}"
	}
	return ""
}

fn main() {
	b := Box{
		v: 3
	}
	println(if_stmt(b))
	println(if_expr(b))
	println(conjunction(b))
	println(if_conjunction(b))
	println(match_stmt(b))
	println(match_expr(b))
	println(copied(b))
	println(interpolated(b))
	println(if_stmt(b))
	println(float_sum(Box{ v: 1.25 }))
	println(match_stmt(Box{ v: 1.5 }))
	println(match_stmt(Box{ v: u8(7) }))
	println(match_expr(Box{ v: u8(7) }))
	println(enum_value(Box{ v: Kind.two }))
	println(string_len(Box{ v: "abc" }))
}
'

// A member narrowed to a number, bool, rune or enum variant (`if b.v is int`) reads as the
// value behind the payload pointer: arithmetic and declarations use the value, rather than
// doing pointer arithmetic (`*(__v1+4)`) or binding the pointer.
fn test_fastc_scalar_member_smartcasts_read_values() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_narrowed_payload_case('member_smartcast_value')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['7', '6', 'true', '2', '103', '1003',
		'9', 'v=4', '7', '1.75', '3', '57', '8', '2', '4'], run.output
}

const fastc_narrowed_negated_propagation_source = 'module main

fn maybe(ok bool) !int {
	if ok {
		return 5
	}
	return error("no")
}

fn negated_cast(ok bool) !i64 {
	return -i64(maybe(ok)!)
}

fn negated_group(ok bool) !int {
	value := -(maybe(ok)!)
	return value
}

fn negated_cast_minus_one(ok bool) !i64 {
	value := -i64(maybe(ok)!) - 1
	return value
}

fn main() {
	assert (negated_cast(true) or { 0 }) == -5
	assert (negated_cast(false) or { 1 }) == 1
	assert (negated_group(true) or { 0 }) == -5
	assert (negated_group(false) or { 1 }) == 1
	assert (negated_cast_minus_one(true) or { 0 }) == -6
	assert (negated_cast_minus_one(false) or { 1 }) == 1
	println("ok")
}
'

// A unary minus over a group that propagates an error (`-i64(f()!)`, `-(f()!)`) must lower
// the `!` like any other operand, instead of copying it into the C.
fn test_fastc_negated_group_lowers_propagation() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_narrowed_payload_case('negated_propagation')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const fastc_narrowed_option_payload_type_source = 'module main

fn real(ok bool) !f64 {
	if ok {
		return 5
	}
	return error("no")
}

fn small() ?f32 {
	return 1.5
}

fn small_value(x f32) ?f32 {
	return x
}

fn byte_value() ?u8 {
	return 200
}

fn wide() ?int {
	return 6000000000
}

fn main() {
	assert (real(true) or { 0.0 }) == 5.0
	assert (real(false) or { -1.0 }) == -1.0
	assert (small() or { 0.0 }) == f32(1.5)
	assert (small_value(2.5) or { 0.0 }) == f32(2.5)
	assert (byte_value() or { 0 }) == 200
	assert (wide() or { 0 }) == 6000000000
	println("ok")
}
'

// The caller reads an option or result payload as the declared payload type, so a
// returned number of another type (`return 5` in a `!f64` function) is boxed as that type.
fn test_fastc_option_payload_is_boxed_as_the_declared_type() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_narrowed_payload_case('option_payload_type')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}
