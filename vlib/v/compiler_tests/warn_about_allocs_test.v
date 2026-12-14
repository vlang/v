import os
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
@[unsafe]
fn test_warn_about_allocs_reports_implicit_allocations() {
	root := os.join_path(os.vtmp_dir(), 'v3_warn_allocs_implicit_${tempname.unique_token()}')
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
	mut entries := []Entry{cap: 2} @[freed]
	entry := Entry{
		base: 1
	}
	entries.insert(0, entry)
	kept := Entry{
		base: 2
	} @[freed]
	entries.insert(0, kept)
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
	root := os.join_path(os.vtmp_dir(), 'v3_warn_allocs_review_${tempname.unique_token()}')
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
	root := os.join_path(os.vtmp_dir(), 'v3_warn_allocs_${tempname.unique_token()}')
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
	root := os.join_path(os.vtmp_dir(), 'v3_warn_value_param_${tempname.unique_token()}')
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
