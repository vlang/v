import arrays.parallel
import math
import os
import runtime
import strings
import v.cmdexec
import v.tempname

fn compile_warn_allocs(args []string) os.Result {
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VFLAGS': ''
	})
}

// The allocations the source does not show: `&T{}`, a value becoming an
// interface without a cast, slices that copy, and locals lowering moves to
// the heap. They were the leaks -warn-about-allocs missed in a kernel built
// with -gc none.
fn test_warn_about_allocs_reports_implicit_allocations() {
	root := os.join_path(os.vtmp_dir(), 'v_warn_allocs_implicit_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "interface Resource {
mut:
	close()
}

struct File {
mut:
	fd int
}

fn (mut f File) close() {}

struct Node {
mut:
	resource &Resource = unsafe { nil }
}

struct Entry {
	base u64
}

interface Speaker {
	speak() string
}

struct Dog {
	name string
}

fn (d &Dog) speak() string {
	return d.name
}

fn hold(r &Resource) {}

fn say(s Speaker) string {
	return s.speak()
}

fn open_file() &Resource {
	f := &File{}
	return f
}

fn main() {
	mut f := &File{}
	hold(f)
	mut node := Node{
		resource: f
	}
	node.resource = f
	fixed := [1, 2, 3]!
	copied := fixed[..]
	text := 'hello world'
	word := text[0..5]
	mut entries := []Entry{cap: 3} @[freed]
	entry := Entry{
		base: 1
	}
	retain(entry)
	kept := Entry{
		base: 2
	} @[freed]
	retain(kept)
	// `insert` and `prepend` copy the value, so the local stays on the stack.
	inserted := Entry{
		base: 3
	}
	entries.insert(0, inserted)
	entries.prepend(inserted)
	dog := &Dog{
		name: 'rex'
	} @[freed]
	println(say(dog))
	println(say(Dog{ name: 'fido' }))
	mut speakers := []Speaker{cap: 1} @[freed]
	speakers << Dog{
		name: 'spot'
	}
	println(copied.len + word.len + entries.len + speakers.len)
	println(open_file() != unsafe { nil })
	// Slices written through share the fixed array: none of these copy.
	mut digits := [4, 3, 2, 1]!
	fill(mut digits[2..])
	digits[..2].sort()
	digits[1..3].reverse_in_place()
	copy(mut digits[..2], [7, 8]!)
	println(digits)
}

fn retain(data voidptr) {}

fn fill(mut values []int) {
	for i in 0 .. values.len {
		values[i] = 9
	}
}
")!
	output := os.join_path(root, 'main.c')
	plain := compile_warn_allocs(['-silent', '-nocache', '-o', output, source])
	assert plain.exit_code == 0, plain.output
	assert !plain.output.contains('allocation ('), plain.output

	warned := compile_warn_allocs(['-silent', '-nocache', '-warn-about-allocs', '-o', output, source])
	assert warned.exit_code == 0, warned.output
	// `&File{}` twice; `&Dog{}` is freed. hold(f), the field, the assignment,
	// the return, and a Dog value passed and appended: a pointer passed as a
	// value interface boxes nothing.
	for description, count in {
		'struct on the heap':                           2
		'conversion to interface':                      6
		'slice of a fixed array':                       1
		'string slice':                                 1
		'local moved to the heap: its address escapes': 1
	} {
		message := 'allocation (${description})'
		assert warned.output.count(message) == count, '${message}\n${warned.output}'
	}
	assert warned.output.contains('main.v:47:7: warning: allocation (conversion to interface)'), warned.output
	assert warned.output.contains('main.v:57:2: warning: allocation (local moved to the heap: its address escapes)'), warned.output

	as_errors := compile_warn_allocs(['-silent', '-nocache', '-W', '-warn-about-allocs', '-o',
		output, source])
	assert as_errors.exit_code != 0, as_errors.output
	assert as_errors.output.contains('error: allocation (struct on the heap)'), as_errors.output
}

// Review regressions: a value cast to a concrete type or an alias is still
// boxed; values returned with others, plainly or as a Result, are boxed too;
// and a `@[heap]` local a comptime `$for` expands is reported unless it is
// `@[freed]`, whether or not the transform runs in parallel.
fn test_warn_about_allocs_reports_casts_multi_returns_and_expanded_locals() {
	root := os.join_path(os.vtmp_dir(), 'v_warn_allocs_review_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "interface Speaker {
	speak() string
}

struct Dog {
	name string
}

fn (d &Dog) speak() string {
	return d.name
}

type Hound = Dog

fn (h &Hound) speak() string {
	return 'woof'
}

fn say(s Speaker) string {
	return s.speak()
}

fn pair() (Speaker, int) {
	return Dog{
		name: 'fido'
	}, 1
}

fn result_pair() !(Speaker, int) {
	return Dog{
		name: 'rex'
	}, 2
}

fn main() {
	println(say(Dog(Dog{ name: 'fido' })))
	println(say(Hound(Dog{ name: 'max' })))
	s, n := pair()
	r, m := result_pair() or { panic(err) }
	println(s.speak())
	println(r.speak())
	println(n + m)
}
")!
	warned := compile_warn_allocs(['-silent', '-nocache', '-warn-about-allocs', '-o',
		os.join_path(root, 'main.c'), source])
	assert warned.exit_code == 0, warned.output
	assert warned.output.count('allocation (conversion to interface)') == 4, warned.output
	for position in ['24:9', '30:9', '36:14', '37:14'] {
		assert warned.output.contains('main.v:${position}: warning: allocation (conversion to interface)'), warned.output
	}

	// Enough functions for the transform to split its work between workers.
	mut expanded := strings.new_builder(16384)
	expanded.write_string('@[heap]
struct Tag {
	name string
}

struct Config {
	width  int
	height int
}

fn keep(t &Tag) int {
	return t.name.len
}

fn tags[T]() int {
	mut total := 0
	\$for field in T.fields {
		tag := Tag{
			name: field.name
		}
		total += keep(tag)
	}
	return total
}

fn freed_tags[T]() int {
	mut total := 0
	\$for field in T.fields {
		tag := Tag{
			name: field.name
		} @[freed]
		total += keep(tag)
	}
	return total
}
')
	for i in 0 .. 300 {
		expanded.write_string('\nfn filler_${i}() int {\n\treturn ${i}\n}\n')
	}
	expanded.write_string('\nfn main() {\n\tmut sum := tags[Config]() + freed_tags[Config]()\n')
	for i in 0 .. 300 {
		expanded.write_string('\tsum += filler_${i}()\n')
	}
	expanded.write_string('\tprintln(sum)\n}\n')
	expanded_source := os.join_path(root, 'expanded.v')
	os.write_file(expanded_source, expanded.str())!
	for parallel in [true, false] {
		mut args := ['-silent', '-nocache', '-warn-about-allocs', '-o',
			os.join_path(root, 'expanded.c'), expanded_source]
		if !parallel {
			args.prepend('-no-parallel')
		}
		result := compile_warn_allocs(args)
		assert result.exit_code == 0, result.output
		assert result.output.count('allocation (local of a `@[heap]` struct)') == 1, result.output
		assert result.output.contains('expanded.v:18:3: warning: allocation (local of a `@[heap]` struct)'), result.output
	}
}

fn test_warn_about_allocs_reports_v1_allocation_sites() {
	root := os.join_path(os.vtmp_dir(), 'v_warn_allocs_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "type Name = string

interface Speaker {
	speak()
}

type Expr = Speaker

struct Person {}

type PersonPtr = &Person

fn (p Person) speak() {}

fn (p PersonPtr) speak() {}

fn box_pointer(p &Person) &Speaker {
	return &Speaker(p)
}

fn box_interface(s Speaker) &Speaker {
	return &Speaker(s)
}

fn replace_freed(mut arrays [][]int) {
	arrays[[0][0]] = [1] @[freed]
}

fn array_length(values []int) int {
	return values.len
}

fn main() {
	name := 'V'
	array := [1, 2, 3]
	reserved := []int{cap: 1}
	interpolation := 'hello \${name}'
	concatenation := 'hello ' + name
	alias_string_left := Name('a') + 'b'
	alias_string_right := 'a' + Name('b')
	speaker := Speaker(Person{})
	alias_speaker := Expr(Person{})
	person := Person{}
	pointer_alias_speaker := Speaker(PersonPtr(&person))
	pointer_speaker := box_pointer(&person)
	interface_speaker := box_interface(speaker)
	mut arrays := [][]int{}
	replace_freed(mut arrays)
	freed := ['\${name}' + name] @[freed]
	callback := fn () {
		values := [1, 2, 3]
		println(values)
	} @[freed]
	freed_branch := if name.len > 0 {
		unrelated := [4]
		println(unrelated)
		[5]
	} else {
		[6]
	} @[freed]
	freed_length := array_length([7]) @[freed]
	freed_length_projection := ('a' + name).len @[freed]
	freed_index_projection := [8][0] @[freed]
	freed_comparison := ('b' + name) == 'bV' @[freed]
	freed_membership := 1 in [1] @[freed]
	freed_concat := ('c' + name) + 'V' @[freed]
	freed_type_check := Speaker(Person{}) is Person @[freed]
	freed_negated_type_check := Speaker(Person{}) !is Person @[freed]
	freed_as := (Speaker(Person{}) as Person) @[freed]
	println(array)
	println(reserved)
	println(interpolation)
	println(concatenation)
	println(alias_string_left)
	println(alias_string_right)
	speaker.speak()
	alias_speaker.speak()
	pointer_alias_speaker.speak()
	pointer_speaker.speak()
	interface_speaker.speak()
	println(freed)
	println(freed_branch)
	println(freed_length)
	println(freed_length_projection)
	println(freed_index_projection)
	println(freed_comparison)
	println(freed_membership)
	println(freed_concat)
	println(freed_type_check)
	println(freed_negated_type_check)
	freed_as.speak()
	callback()
}
")!

	output := os.join_path(root, 'main.c')
	plain := compile_warn_allocs(['-silent', '-nocache', '-o', output, source])
	assert plain.exit_code == 0, plain.output
	assert !plain.output.contains('allocation ('), plain.output

	warned := compile_warn_allocs(['-silent', '-nocache', '-warn-about-allocs', '-o', output, source])
	assert warned.exit_code == 0, warned.output
	for description in ['array initialization', 'string interpolation', 'string concatenation',
		'cast to interface'] {
		message := 'allocation (${description})'
		expected_count := if description == 'string concatenation' {
			5
		} else if description == 'cast to interface' {
			8
		} else if description == 'array initialization' {
			8
		} else {
			1
		}
		assert warned.output.count(message) == expected_count, warned.output
		assert warned.output.contains('warning: ${message}'), warned.output
	}

	as_errors := compile_warn_allocs(['-silent', '-nocache', '-W', '-warn-about-allocs', '-o',
		output, source])
	assert as_errors.exit_code != 0, as_errors.output
	for description in ['array initialization', 'string interpolation', 'string concatenation',
		'cast to interface'] {
		assert as_errors.output.contains('error: allocation (${description})'), as_errors.output
	}

	runtime_typeof_source := os.join_path(root, 'runtime_typeof.v')
	os.write_file(runtime_typeof_source, "type RuntimeValue = int | string

fn main() {
	name := 'V'
	println(unsafe { typeof(RuntimeValue('d' + name)) })
}
")!
	runtime_typeof := compile_warn_allocs(['-silent', '-nocache', '-warn-about-allocs', '-o',
		os.join_path(root, 'runtime_typeof.c'), runtime_typeof_source])
	assert runtime_typeof.exit_code == 0, runtime_typeof.output
	assert runtime_typeof.output.count('allocation (string concatenation)') == 1, runtime_typeof.output

	assignment_source := os.join_path(root, 'assignment_attribute.v')
	os.write_file(assignment_source, 'fn main() {
	freed := [1] @[freed]
	[2].map(it * 2)
	println(freed)
}
')!
	assignment := compile_warn_allocs(['-silent', '-nocache', '-o',
		os.join_path(root, 'assignment_attribute.c'), assignment_source])
	assert assignment.exit_code == 0, assignment.output

	invalid_assignment_attribute_source := os.join_path(root, 'invalid_assignment_attribute.v')
	os.write_file(invalid_assignment_attribute_source, 'fn main() {
	values := [1] @[freed: false]
	println(values)
}
')!
	invalid_assignment_attribute := compile_warn_allocs(['-silent', '-nocache', '-no-retry-compilation',
		'-warn-about-allocs', '-o', os.join_path(root, 'invalid_assignment_attribute.c'),
		invalid_assignment_attribute_source])
	assert invalid_assignment_attribute.exit_code != 0, invalid_assignment_attribute.output
	assert invalid_assignment_attribute.output.contains('assignment attribute `freed` does not accept an argument'), invalid_assignment_attribute.output

	os.write_file(os.join_path(root, 'embedded.txt'), 'V')!
	nonallocating_source := os.join_path(root, 'nonallocating.v')
	os.write_file(nonallocating_source, "import os

const zero_array_size = 0
const embedded = \$embed_file('embedded.txt')

type Token = string

interface Speaker {
	speak()
}

struct Person {}

type PersonPtr = &Person

fn (p Person) speak() {}

fn (p PersonPtr) speak() {}

fn (a Token) + (b Token) Token {
	_ = b
	return a
}

fn box(p &Person) Speaker {
	return Speaker(p)
}

fn box_alias(p PersonPtr) Speaker {
	return Speaker(p)
}

fn preserve_box(p &Speaker) &Speaker {
	return &Speaker(p)
}

fn fixed_array() [3]int {
	return [3]int[1, 2, 3]
}

fn empty_fixed_array() [3]int {
	return [3]int{}
}

fn initialized_fixed_array() [3]int {
	return [3]int{init: 1}
}

fn inferred_fixed_array() [3]int {
	return [1, 2, 3]!
}

fn empty_dynamic_array() []int {
	return []int{}
}

fn zero_length_capacity_array() []int {
	return []int{len: 0, cap: 0}
}

fn constant_zero_length_capacity_array() []int {
	return []int{len: zero_array_size, cap: zero_array_size + 0}
}

fn receive_channel(ch chan int) {
	select {
		value := <-ch {
			println(value)
		}
	}
}

fn main() {
	\$dbg
	println(os.args.len)
	channel := chan int{cap: 1}
	channel <- 1
	receive_channel(channel)
	println(Token('a') + Token('b'))
	person := Person{}
	speaker := box(&person)
	speaker.speak()
	speaker_pointer := preserve_box(&speaker)
	speaker_pointer.speak()
	converted := Speaker(speaker)
	converted.speak()
	value := 42
	callback := fn [value] () int {
		return value
	}
	println(callback())
	println(fixed_array())
	println(empty_fixed_array())
	println(initialized_fixed_array())
	println(inferred_fixed_array())
	println(empty_dynamic_array())
	println(zero_length_capacity_array())
	println(constant_zero_length_capacity_array())
	println(typeof([1, 2, 3]).name)
	println(embedded.len)
}
")!
	nonallocating := compile_warn_allocs(['-silent', '-nocache', '-W', '-warn-about-allocs', '-o',
		os.join_path(root, 'nonallocating.c'), nonallocating_source])
	assert nonallocating.exit_code == 0, nonallocating.output
	assert !nonallocating.output.contains('allocation ('), nonallocating.output

	cache_project := os.join_path(root, 'cached_import')
	cache_module := os.join_path(cache_project, 'allocmod')
	os.mkdir_all(cache_module)!
	os.write_file(os.join_path(cache_project, 'v.mod'), "Module {
	name: 'warn_allocs_cache'
	subdirs: ['allocmod']
}
")!
	os.write_file(os.join_path(cache_module, 'allocmod.v'), 'module allocmod

pub fn first() int {
	values := [1, 2, 3]
	return values[0]
}
')!
	cache_main := os.join_path(cache_project, 'main.v')
	os.write_file(cache_main, 'module main

import allocmod

fn main() {
	println(allocmod.first())
}
')!
	cache_output := os.join_path(cache_project, 'program')
	cache_environment := {
		'V3CACHE': os.join_path(root, 'module_cache')
		'VTMP':    os.join_path(root, 'cache_vtmp')
		'VFLAGS':  ''
	}
	uncached_import := cmdexec.run_in_merged_with_env(@VEXE, ['-silent', '-nocache',
		'-warn-about-allocs', '-o', cache_output, cache_project], '', cache_environment)
	assert uncached_import.exit_code == 0, uncached_import.output
	assert uncached_import.output.count('allocation (array initialization)') == 1, uncached_import.output
	warm_cache := cmdexec.run_in_merged_with_env(@VEXE, ['-silent', '-warn-about-allocs', '-o',
		cache_output, cache_project], '', cache_environment)
	assert warm_cache.exit_code == 0, warm_cache.output
	assert warm_cache.output.count('allocation (array initialization)') == 1, warm_cache.output
	os.write_file(cache_main, 'module main

import allocmod

fn main() {
	value := allocmod.first()
	println(value)
}
')!
	rebuilt_entry := cmdexec.run_in_merged_with_env(@VEXE, ['-silent', '-warn-about-allocs', '-o',
		cache_output, cache_project], '', cache_environment)
	assert rebuilt_entry.exit_code == 0, rebuilt_entry.output
	assert rebuilt_entry.output.count('allocation (array initialization)') == 1, rebuilt_entry.output

	core_root := os.join_path(root, 'core_module')
	os.mkdir_all(os.join_path(core_root, 'math'))!
	os.write_file(os.join_path(core_root, 'math', 'math.v'), "module math

pub fn allocated(name string) string {
	values := [name]
	return '\${values[0]}' + name
}
")!
	os.write_file(os.join_path(core_root, 'main.v'), "module main

import math

fn main() {
	println(math.allocated('V'))
}
")!

	result := compile_warn_allocs(['-silent', '-nocache', '-warn-about-allocs', '-o',
		os.join_path(core_root, 'main.c'), os.join_path(core_root, 'main.v')])
	assert result.exit_code == 0, result.output
	assert !result.output.contains('allocation ('), result.output
}

fn test_warn_about_allocs_reports_promoted_value_parameter_at_declaration() {
	root := os.join_path(os.vtmp_dir(), 'v_warn_value_param_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	// Request C output only. The unknown foreign body forces a conservative
	// summary through bridge, while read_edge proves a scalar-only borrow.
	os.write_file(source, 'struct Edges {
	values [16]u8
}

fn C.consume_edge(p &u8) int
fn bridge(p &Edges) int { return C.consume_edge(&p.values[0]) }
fn read_edge(p &Edges) int { return int(p.values[0]) }
fn forward_copy(edges Edges) int { return bridge(&edges) }
fn read_copy(edges Edges) int { return read_edge(&edges) }

fn main() {
	println(forward_copy(Edges{}) + read_copy(Edges{}))
}
')!
	output := os.join_path(root, 'main.c')
	message := 'allocation (by-value parameter moved to the heap)'
	plain := compile_warn_allocs(['-silent', '-nocache', '-o', output, source])
	assert plain.exit_code == 0, plain.output
	assert !plain.output.contains(message), plain.output
	for parallel in [true, false] {
		mut args := ['-silent', '-nocache', '-warn-about-allocs', '-o', output, source]
		if !parallel {
			args.prepend('-no-parallel')
		}
		warned := compile_warn_allocs(args)
		assert warned.exit_code == 0, warned.output
		assert warned.output.count(message) == 1, warned.output
		assert warned.output.contains('main.v:8:17: warning: ${message}'), warned.output
		c := os.read_file(output)!
		assert c.contains('memdup(&__esc_') && c.contains('sizeof(main__Edges)')
	}
	as_errors := compile_warn_allocs(['-silent', '-nocache', '-W', '-warn-about-allocs', '-o',
		output, source])
	assert as_errors.exit_code != 0, as_errors.output
	assert as_errors.output.contains('error: ${message}'), as_errors.output
}

// Tests for the warning about a call whose Result nothing handles. Its error is
// lost: the program runs on, or prints the Result as if it were the value. `!`
// at the end passes the error on and an `or {}` block handles it, as does
// `if x := call() {`; returning the call from a function that returns a Result,
// or spawning it, passes it on too. Where the checker already reports the call
// with an error (an assignment, an operand, a typed argument...), no warning is
// added on top.
const fixture_root = os.vtmp_dir()

const result_helpers = "struct Box {}

fn (b Box) risky() !int {
	return error('box')
}

fn Box.make() !Box {
	return error('make')
}

struct Point {
	x int
}

fn fails() !int {
	return error('nope')
}

fn fails_void() ! {
	return error('void')
}

fn maybe() ?int {
	return none
}

fn gen[T]() !T {
	return error('gen')
}

fn takes(n int) {}

fn use(values ...int) {}
"

const prelude = 'module main\n\n' + result_helpers
const os_prelude = 'module main\n\nimport os\n\n' + result_helpers

const either_hint = 'so it should have either an `or {}` block, or `!` at the end'
const defer_hint = 'so it should have an `or {}` block at the end'

enum Want {
	warning       // a warning at the call
	defer_warning // the same, where only an `or {}` block can handle it
	error_only    // the error the checker already reports, and no warning
	nothing       // handled or passed on: nothing at all
}

struct Case {
	name  string
	code  string // the body of main; «call» marks the call checked
	extra string // top-level code, when the call is there instead
	want  Want
}

struct CaseResult {
	compile os.Result
	at      []string
}

const cases = [
	// the call as a statement: its error is dropped
	Case{'stmt', '«fails()»', '', .warning},
	Case{'stmt_void', '«fails_void()»', '', .warning},
	Case{'stmt_method', 'b := Box{}\n\t«b.risky()»', '', .warning},
	Case{'stmt_static', '«Box.make()»', '', .warning},
	// a function of a module is reported at its name, as the checker does elsewhere
	Case{'stmt_module', "os.«ls('.')»", '', .warning},
	Case{'stmt_generic', '«gen[int]()»', '', .warning},
	Case{'stmt_closure', 'f := fn () !int {\n\t\treturn 1\n\t}\n\t«f()»', '', .warning},
	Case{'stmt_in_if', 'if arguments().len > 0 {\n\t\t«fails()»\n\t}', '', .warning},
	Case{'stmt_in_for', 'for _ in 0 .. 1 {\n\t\t«fails()»\n\t}', '', .warning},
	Case{'stmt_in_match', 'match arguments().len {\n\t\t1 { «fails()» }\n\t\telse {}\n\t}', '', .warning},
	Case{'stmt_in_unsafe', 'unsafe {\n\t\t«fails()»\n\t}', '', .warning},
	Case{'stmt_in_result_fn', 'g() or {}', 'fn g() ! {\n\t«fails()»\n}\n', .warning},
	Case{'stmt_paren', '(«fails()»)', '', .warning},
	Case{'stmt_in_defer', 'defer {\n\t\t«fails()»\n\t}', '', .defer_warning},
	// a value that nothing unwraps: the Result itself is printed or kept
	Case{'arg_println', 'println(«fails()»)', '', .warning},
	Case{'arg_dump', 'dump(«fails()»)', '', .warning},
	Case{'interpolation', "println('v=\${«fails()»}')", '', .warning},
	Case{'assign_blank', '_ = «fails()»', '', .warning},
	Case{'array_literal', 'a := [«fails()»]\n\tprintln(a)', '', .warning},
	// already an error
	Case{'arg_int', 'takes(«fails()»)', '', .error_only},
	Case{'arg_variadic', 'use(1, «fails()»)', '', .error_only},
	Case{'receiver', 'println(«fails()».str())', '', .error_only},
	Case{'assign_decl', 'x := «fails()»\n\tprintln(x)', '', .error_only},
	Case{'assign_mut', 'mut n := 0\n\tn = «fails()»\n\tprintln(n)', '', .error_only},
	Case{'assign_plus', 'mut n := 0\n\tn += «fails()»\n\tprintln(n)', '', .error_only},
	Case{'infix', 'println(«fails()» + 1)', '', .error_only},
	Case{'array_append', 'mut a := [1]\n\ta << «fails()»\n\tprintln(a)', '', .error_only},
	Case{'map_literal', "m := {\n\t\t'a': «fails()»\n\t}\n\tprintln(m)", '', .error_only},
	Case{'struct_field', 'p := Point{\n\t\tx: «fails()»\n\t}\n\tprintln(p)', '', .error_only},
	Case{'index', 'a := [1, 2]\n\tprintln(a[«fails()»])', '', .error_only},
	Case{'return_int_fn', 'println(g())', 'fn g() int {\n\treturn «fails()»\n}\n', .error_only},
	// handled, or passed on
	Case{'return_result_fn', 'println(g() or { 0 })', 'fn g() !int {\n\treturn «fails()»\n}\n', .nothing},
	Case{'return_result_match', 'println(g(1) or { 0 })', 'fn g(n int) !int {\n\treturn match n {\n\t\t1 { «fails()» }\n\t\telse { error("other") }\n\t}\n}\n', .nothing},
	Case{'return_result_match_void', 'g(1) or {}', 'fn g(n int) ! {\n\treturn match n {\n\t\t1 { «fails_void()» }\n\t\telse { error("other") }\n\t}\n}\n', .nothing},
	Case{'return_result_if', 'println(g(true) or { 0 })', 'fn g(ok bool) !int {\n\treturn if ok { «fails()» } else { error("other") }\n}\n', .nothing},
	Case{'return_result_nested_branch', 'println(g(1) or { 0 })', 'fn g(n int) !int {\n\treturn (match n {\n\t\t1 { if n > 0 { «fails()» } else { error("inner") } }\n\t\telse { error("other") }\n\t})\n}\n', .nothing},
	Case{'non_tail_in_returned_match', 'println(g(1) or { 0 })', 'fn g(n int) !int {\n\treturn match n {\n\t\t1 { «fails()»\n\t\t\t1 }\n\t\telse { 0 }\n\t}\n}\n', .warning},
	Case{'handled_if', 'x := if arguments().len > 0 { «fails()» } else { fails() } or { 0 }\n\tprintln(x)', '', .nothing},
	Case{'handled_nested_branch', 'x := if arguments().len > 0 { match arguments().len { 1 { «fails()» } else { fails() } } } else { fails() } or { 0 }\n\tprintln(x)', '', .nothing},
	Case{'propagated_if', 'println(g() or { 0 })', 'fn g() !int {\n\treturn (if arguments().len > 0 { «fails()» } else { fails() })!\n}\n', .nothing},
	Case{'non_tail_in_handled_if', 'x := if arguments().len > 0 { «fails()»\n\t\tfails() } else { fails() } or { 0 }\n\tprintln(x)', '', .warning},
	Case{'spawn', 't := spawn «fails()»\n\tprintln(t.wait() or { 0 })', '', .nothing},
	Case{'or_block', 'x := «fails()» or { 0 }\n\tprintln(x)', '', .nothing},
	Case{'or_stmt', '«fails()» or { println(err) }', '', .nothing},
	Case{'or_panic', '«fails_void()» or { panic(err) }', '', .nothing},
	Case{'bang_in_result_fn', 'g() or {}', 'fn g() ! {\n\t«fails()»!\n}\n', .nothing},
	Case{'bang_arg', 'g() or {}', 'fn g() ! {\n\tprintln(«fails()»!)\n}\n', .nothing},
	Case{'bang_interpolation', 'g() or {}', "fn g() ! {\n\tprintln('v=\${«fails()»!}')\n}\n", .nothing},
	Case{'if_guard', 'if x := «fails()» {\n\t\tprintln(x)\n\t}', '', .nothing},
	Case{'or_arg', 'println(«fails()» or { 0 })', '', .nothing},
	Case{'or_in_defer', 'defer {\n\t\t«fails()» or {}\n\t}', '', .nothing},
	Case{'or_interpolation', "println('v=\${«fails()» or { 0 }}')", '', .nothing},
	// an Option, not a Result: nothing is lost by dropping it
	Case{'option_stmt', '«maybe()»', '', .nothing},
	Case{'option_arg', 'println(«maybe()»)', '', .nothing},
]

fn unmarked(text string) string {
	return text.replace('«', '').replace('»', '')
}

fn marked_program(c Case) string {
	prefix := if c.name == 'stmt_module' { os_prelude } else { prelude }
	return '${prefix}\n${c.extra}\nfn main() {\n\t${c.code}\n}\n'
}

fn program(c Case) string {
	return unmarked(marked_program(c))
}

// call_position returns the line and column, 1-based, of the marked call.
fn call_position(c Case) (int, int) {
	lines := marked_program(c).all_before('«').split('\n')
	return lines.len, lines.last().runes().len + 1
}

// write_program writes `source` as main.v of a new directory, and returns it.
fn write_program(name string, source string) string {
	dir := os.join_path(fixture_root, 'v_unhandled_result_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	os.write_file(os.join_path(dir, 'main.v'), source) or { panic(err) }
	return dir
}

// build_program compiles the program in `dir` to capture warnings for valid programs.
fn build_program(dir string, env map[string]string, flags ...string) os.Result {
	return cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', '-nocolor', ...flags,
		'-o', os.join_path(dir, 'prog'), os.join_path(dir, 'main.v')], '', env)
}

// Index by filename and line, keeping the column, severity and message for each call.
fn diagnostics_by_line(output string) map[string][]string {
	mut found := map[string][]string{}
	for line in output.split_into_lines() {
		location, message := line.split_once(': ') or { continue }
		if !location.contains('.v:') {
			continue
		}
		key := os.file_name(location.all_before_last(':'))
		column := location.all_after_last(':')
		found[key] << '${column}:${message}'
	}
	return found
}

fn build_case_batch(name string, batch []Case, compiler_env map[string]string, expected_exit int) map[string]CaseResult {
	modules := batch.map('result_${it.name}')
	imports := modules.map('import ${it}').join('\n')
	calls := modules.map('\t${it}.exercise()').join('\n')
	dir := write_program(name, 'module main\n\n${imports}\n\nfn main() {\n${calls}\n}\n')
	defer { os.rmdir_all(dir) or {} }
	for i, c in batch {
		module_name := modules[i]
		module_dir := os.join_path(dir, module_name)
		os.mkdir(module_dir) or { panic(err) }
		filename := '${module_name}.v'
		// Call each original main body and keep its diagnostic line and column.
		source := program(c).replace_once('module main\n', 'module ${module_name}\n').replace_once('\nfn main()',
			'\npub fn exercise()')
		os.write_file(os.join_path(module_dir, filename), source) or { panic(err) }
	}
	// A batch can exceed the default diagnostic limit.
	result := build_program(dir, compiler_env, '-message-limit', '1000')
	assert result.exit_code == expected_exit, result.output
	diagnostics := diagnostics_by_line(result.output)
	mut results := map[string]CaseResult{}
	for i, c in batch {
		line, _ := call_position(c)
		results[c.name] = CaseResult{result, diagnostics['${modules[i]}.v:${line}']}
	}
	return results
}

fn build_case_matrix(compiler_env map[string]string, workers int) []CaseResult {
	// Custom flags can limit diagnostics or change how the modules resolve.
	if os.getenv('VFLAGS').trim_space() in ['', '-gc none'] {
		// Checker errors can stop the build before warnings are produced.
		valid := build_case_batch('valid', cases.filter(it.want != .error_only), compiler_env, 0)
		invalid := build_case_batch('invalid', cases.filter(it.want == .error_only), compiler_env, 1)
		return cases.map(if it.want == .error_only { invalid[it.name] } else { valid[it.name] })
	}
	return parallel.amap(cases, fn [compiler_env] (c Case) CaseResult {
		dir := write_program(c.name, program(c))
		defer { os.rmdir_all(dir) or {} }
		result := build_program(dir, compiler_env)
		line, _ := call_position(c)
		return CaseResult{result, diagnostics_by_line(result.output)['main.v:${line}']}
	}, workers: workers)
}

fn test_a_call_whose_result_nothing_handles_is_warned_about() {
	cpu_budget := math.max(1, math.min(runtime.nr_jobs(), runtime.nr_cpus()))
	workers := math.min(4, cpu_budget)
	compiler_env := {
		'VJOBS': (cpu_budget / workers).str()
	}
	results := build_case_matrix(compiler_env, workers)
	mut wrong := []string{}
	for i, c in cases {
		result := results[i].compile
		output := result.output
		line, col := call_position(c)
		at := results[i].at
		warnings := at.filter(it.contains('warning:'))
		errors := at.filter(it.contains('error:'))
		ok := match c.want {
			.warning {
				warnings.len == 1 && warnings[0].starts_with('${col}:')
					&& warnings[0].contains('returns `!') && warnings[0].ends_with(either_hint)
					&& errors.len == 0
			}
			.defer_warning {
				warnings.len == 1 && warnings[0].starts_with('${col}:')
					&& warnings[0].ends_with(defer_hint) && errors.len == 0
			}
			.error_only {
				errors.len > 0 && warnings.len == 0
			}
			.nothing {
				at.len == 0 && result.exit_code == 0
			}
		}
		if !ok {
			wrong << if c.want == .nothing && result.exit_code != 0 {
				'${c.name} (${c.want}): compilation failed\n${output}'
			} else {
				'${c.name} (${c.want}) at ${line}:${col}: ${at}'
			}
		}
	}
	assert wrong.len == 0, wrong.join('\n')
}

// The exact words: those of the errors the checker gives these calls elsewhere,
// with the call named as it is written.
fn test_the_warning_names_the_call_and_its_result_type() {
	dir := write_program('names', os_prelude + "\nfn main() {\n\tfails()\n\tb := Box{}\n\tb.risky()\n\tos.ls('.')\n\tfails_void()\n}\n")
	defer {
		os.rmdir_all(dir) or {}
	}
	output := build_program(dir, map[string]string{}).output
	lines := output.split_into_lines()
	for expected in ['warning: fails() returns `!int`, ${either_hint}',
		'warning: b.risky() returns `!int`, ${either_hint}',
		'warning: os.ls() returns `![]string`, ${either_hint}'] {
		assert lines.any(it.ends_with(expected)), '${expected}\n${output}'
	}
	assert lines.filter(it.contains('warning:') && it.contains('returns `!')).len == 4, output
	assert !output.contains('error:'), output
}

// `v run` shows the warning and runs the program, which goes on without the error.
fn test_v_run_warns_and_runs_the_program() {
	dir := write_program('run', prelude + "\nfn main() {\n\tfails()\n\tprintln('after the call')\n}\n")
	defer {
		os.rmdir_all(dir) or {}
	}
	res := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', os.join_path(dir, 'main.v')])
	assert res.exit_code == 0, res.output
	assert res.output.contains('warning: fails() returns `!int`, ${either_hint}'), res.output
	assert res.output.contains('after the call'), res.output
}

const strict_calls = {
	'werror':          '«fails()»'
	'discarded_match': '_ = match 1 {\n\t\t1 { «fails()» }\n\t\telse { error("other") }\n\t}'
}

struct StrictCallCheck {
mut:
	result os.Result
}

const strict_call_check = &StrictCallCheck{}

fn check_strict_call(name string) {
	flags := os.getenv('VFLAGS')
	limited := flags.contains('-message-limit') || flags.contains('-Wfatal-errors')
	// Both calls produce the same error. Mark only the call this test expects.
	mut statements := []string{}
	for key, code in strict_calls {
		if key == name {
			statements << code
		} else if !limited {
			statements << unmarked(code)
		}
	}
	c := Case{ code: statements.join('\n\t') }
	mut check := strict_call_check
	if limited || check.result.output == '' {
		// Keep unrelated notices out of the message limit.
		dir := write_program(name, program(c))
		defer { os.rmdir_all(dir) or {} }
		check.result = os.exec([@VEXE, '-nocache', '-W', '-check', '-nocolor', '-n',
			os.join_path(dir, 'main.v')])
	}
	result := check.result
	assert result.exit_code != 0, result.output
	line, col := call_position(c)
	at := diagnostics_by_line(result.output)['main.v:${line}']
	assert '${col}:error: fails() returns `!int`, ${either_hint}' in at, '${name} at ${line}:${col}\n${result.output}'
}

// With -W, warnings are errors: this one too.
fn test_the_warning_is_an_error_with_w() {
	check_strict_call('werror')
}

// Discarding a match result must not gain the returned-branch exemption.
fn test_a_discarded_match_result_is_an_error_with_w() {
	check_strict_call('discarded_match')
}

fn test_handled_branch_results_compile_with_w() {
	batch := cases.filter(it.name in ['handled_if', 'handled_nested_branch', 'propagated_if'])
	// Give each original body its own function so local declarations stay scoped.
	functions := batch.map('${unmarked(it.extra)}\nfn ${it.name}() {\n\t${unmarked(it.code)}\n}')
	calls := batch.map('\t${it.name}()')
	source := prelude + '\n${functions.join('\n\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n'
	dir := write_program('strict_handled_branches', source)
	defer { os.rmdir_all(dir) or {} }
	res := os.exec([@VEXE, '-nocache', '-W', '-check', '-nocolor', os.join_path(dir, 'main.v')])
	assert res.exit_code == 0, res.output
}
