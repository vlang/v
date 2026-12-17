import os
import v.cmdexec
import v.tempname

struct MandatoryAllocatorCase {
	name     string
	source   string
	accepted bool
	strict   bool = true
}

fn allocator_test_dir(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'mandatory_allocator_${name}_${tempname.unique_token()}')
	os.mkdir_all(root)!
	return root
}

fn test_mandatory_allocator_contracts_in_build_and_check() {
	root := allocator_test_dir('contracts')!
	defer { os.rmdir_all(root) or {} }
	cases := [
		MandatoryAllocatorCase{
			name:     'scalar_recursion'
			accepted: true
			source:   'fn sum(n int) int { if n == 0 { return 0 }; return n + sum(n - 1) }
fn main() { if sum(5) != 15 { panic("wrong sum") } }
'
		},
		MandatoryAllocatorCase{
			name:     'explicit_and_forwarded'
			accepted: true
			source:   'import arena
@[allocator]
fn leaf(n int) int { assert allocator.is_current(); return [n, n + 1].len }
@[allocator]
fn middle(n int) int { return leaf(n) }
@[allocator]
fn outer(n int) int { return middle(n) }
fn main() { if outer(arena.heap_allocator(), 7) != 2 { panic("wrong count") } }
'
		},
		MandatoryAllocatorCase{
			name:     'generic_forwarding'
			accepted: true
			source:   'import arena
@[allocator]
fn leaf[T](value T) int { assert allocator.is_current(); return [value].len }
@[allocator]
fn outer[T](value T) int { return leaf[T](value) }
fn main() { if outer[int](arena.heap_allocator(), 7) != 1 { panic("wrong count") } }
'
		},
		MandatoryAllocatorCase{
			name:     'method_forwarding'
			accepted: true
			source:   'import arena
struct Writer { base int }
@[allocator]
fn (w Writer) leaf(n int) int { assert allocator.is_current(); return [w.base, n].len }
@[allocator]
fn (w Writer) outer(n int) int { return w.leaf(n) }
fn main() { w := Writer{base: 3}; if w.outer(arena.heap_allocator(), 7) != 2 { panic("wrong count") } }
'
		},
		MandatoryAllocatorCase{
			name:     'explicit_override'
			accepted: true
			source:   'import arena
@[allocator]
fn leaf() int { assert allocator.is_current(); return [1].len }
@[allocator]
fn outer() int { return leaf(arena.heap_allocator()) }
fn main() { if outer(arena.heap_allocator()) != 1 { panic("wrong count") } }
'
		},
		MandatoryAllocatorCase{
			name:     'explicit_allocator_from_multiple_return'
			accepted: true
			source:   'import arena
fn allocator_pair() (arena.Allocator, int) { return arena.heap_allocator(), 7 }
@[allocator]
fn leaf(n int) int { return [n].len }
@[allocator]
fn exercise() { assert leaf(allocator_pair()) == 1 }
fn main() { exercise(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'mutable_receiver'
			accepted: true
			source:   'import arena
struct Counter { mut: count int }
@[allocator]
fn (mut c Counter) leaf(n int) { c.count += [n].len }
@[allocator]
fn (mut c Counter) outer(n int) { c.leaf(n) }
@[allocator]
fn exercise() { mut c := Counter{}; c.outer(9); assert c.count == 1 }
fn main() { exercise(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'explicit_closure_capture'
			accepted: true
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
@[allocator]
fn exercise() {
	callback := fn [allocator] () int { return leaf() }
	assert callback() == 1
}
fn main() { exercise(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'dead_generic_branch'
			accepted: true
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
fn choose[T](value T) int {
	$if T is int { return 0 } $else { return leaf() }
}
fn main() { _ = choose[int](1) }
'
		},
		MandatoryAllocatorCase{
			name:     'dead_generic_spawn_branch'
			accepted: true
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
fn choose[T](value T) int {
	$if T is int { return 0 } $else {
		task := spawn leaf()
		return task.wait()
	}
}
fn main() { _ = choose[int](1) }
'
		},
		MandatoryAllocatorCase{
			name:     'comptime_field_body_forwarding'
			accepted: true
			source:   'import arena
struct Item { first int; second int }
@[allocator]
fn leaf() int { return [1].len }
@[allocator]
fn exercise() {
	mut count := 0
	$for field in Item.fields { count += leaf() }
	assert count == 2
}
fn main() { exercise(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'missing_at_entry'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
fn main() { _ = leaf() }
'
		},
		MandatoryAllocatorCase{
			name:     'wrong_allocator_type'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf(n int) int { return n }
fn main() { _ = leaf(123, 7) }
'
		},
		MandatoryAllocatorCase{
			name:     'plain_helper_cannot_inherit_dynamically'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
fn middle() int { return leaf() }
@[allocator]
fn outer() int { return middle() }
fn main() { _ = outer(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'uncaptured_closure_cannot_inherit'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
@[allocator]
fn exercise() {
	callback := fn () int { return leaf() }
	_ = callback()
}
fn main() { exercise(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'spawn_requires_explicit_allocator'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn worker() int { return [1].len }
@[allocator]
fn exercise() { task := spawn worker(); _ = task.wait() }
fn main() { exercise(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'live_generic_branch_requires_context'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
fn choose[T](value T) int {
	$if T is int { return 0 } $else { return leaf() }
}
fn main() { _ = choose[string]("value") }
'
		},
		MandatoryAllocatorCase{
			name:     'live_generic_spawn_requires_allocator'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
fn choose[T](value T) int {
	$if T is int { return 0 } $else {
		task := spawn leaf()
		return task.wait()
	}
}
fn main() { _ = choose[string]("value") }
'
		},
		MandatoryAllocatorCase{
			name:     'unannotated_array'
			accepted: false
			source:   'fn main() { values := [1, 2]; _ = values.len }
'
		},
		MandatoryAllocatorCase{
			name:     'unannotated_map'
			accepted: false
			source:   'fn main() { values := {"answer": 42}; _ = values.len }
'
		},
		MandatoryAllocatorCase{
			name:     'unannotated_string'
			accepted: false
			source:   'fn main() { n := 42; text := "answer: \${n}"; _ = text.len }
'
		},
		MandatoryAllocatorCase{
			name:     'unannotated_heap_object'
			accepted: false
			source:   'struct Item { value int }
fn main() { item := &Item{value: 7}; _ = item.value }
'
		},
		MandatoryAllocatorCase{
			name:     'transitive_allocation'
			accepted: false
			source:   'fn leaf(n int) int { return n.str().len }
fn middle(n int) int { return leaf(n) }
fn main() { _ = middle(42) }
'
		},
		MandatoryAllocatorCase{
			name:     'unannotated_growth'
			accepted: false
			source:   'import arena
fn append(mut values []int) { values << 42 }
@[allocator]
fn exercise() { mut values := []int{}; append(mut values) }
fn main() { exercise(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'argument_allocates_before_context'
			accepted: false
			source:   'import arena
@[allocator]
fn count(values []int) int { return values.len }
fn main() { _ = count(arena.heap_allocator(), [1, 2]) }
'
		},
		MandatoryAllocatorCase{
			name:     'argument_boxing_before_context'
			accepted: false
			source:   'import arena
interface Value { number() int }
struct Item { n int }
fn (item Item) number() int { return item.n }
@[allocator]
fn consume(value Value) int { return value.number() }
fn main() { _ = consume(arena.heap_allocator(), Item{n: 7}) }
'
		},
		MandatoryAllocatorCase{
			name:     'noalloc_contract_still_applies'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator; noalloc: strict]
fn leaf() int { return [1].len }
fn main() { _ = leaf(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'annotated_main'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn main() {}
'
		},
		MandatoryAllocatorCase{
			name:     'variadic_forwarding'
			accepted: true
			source:   'import arena
@[allocator]
fn count(values ...int) int { assert allocator.is_current(); return values.len }
@[allocator]
fn exercise() int {
	assert count() == 0
	assert count(1) == 1
	assert count(1, 2, 3) == 3
	values := [4, 5]
	assert count(...values) == 2
	assert count(arena.heap_allocator(), 6, 7) == 2
	assert allocator.is_current()
	return count(8)
}
fn main() { if exercise(arena.heap_allocator()) != 1 { panic("wrong count") } }
'
		},
		MandatoryAllocatorCase{
			name:     'variadic_method_forwarding'
			accepted: true
			source:   'import arena
struct Writer { base int }
@[allocator]
fn (w Writer) count(values ...int) int { assert allocator.is_current(); return w.base + values.len }
@[allocator]
fn exercise(w Writer) int { return w.count(1, 2) }
fn main() { if exercise(arena.heap_allocator(), Writer{base: 1}) != 3 { panic("wrong count") } }
'
		},
		MandatoryAllocatorCase{
			name:     'missing_at_variadic_entry'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn count(values ...int) int { return values.len }
fn main() { _ = count(1, 2) }
'
		},
		MandatoryAllocatorCase{
			name:     'annotated_foreign_declaration'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn C.foreign_allocate() voidptr
fn main() {}
'
		},
		MandatoryAllocatorCase{
			name:     'annotated_function_alias'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
type Work = fn () int
fn main() {}
'
		},
		MandatoryAllocatorCase{
			name:     'operator_operand_cannot_spoof_allocator'
			accepted: false
			strict:   false
			source:   'import arena
struct Vec { x int }
@[allocator]
fn (v Vec) + (allocator Vec) Vec {
	values := [v.x, allocator.x]
	return Vec{x: values[0] + values[1]}
}
fn main() { _ = Vec{x: 1} + Vec{x: 2} }
'
		},
	]
	for case in cases {
		source := os.join_path(root, '${case.name}.v')
		os.write_file(source, case.source)!
		for check in [true, false] {
			mut command := [@VEXE, '-gc', 'none']
			if case.strict {
				command << '-explicit-alloc'
			}
			if check {
				command << '-check'
			} else {
				command << ['-o', os.join_path(root, '${case.name}.c')]
			}
			command << source
			result := os.exec(command)
			assert (result.exit_code == 0) == case.accepted, '${case.name}, check=${check}: ${result.output}'
			if !case.accepted {
				diagnostics := result.output.to_lower().split_into_lines().filter(it.contains('error:')).map(it.all_after('error:')).join('\n')
				assert diagnostics.contains('allocator')
					|| (case.name == 'noalloc_contract_still_applies'
						&& diagnostics.contains('noalloc'))
					|| (case.name in ['live_generic_branch_requires_context',
						'live_generic_spawn_requires_allocator']
						&& diagnostics.contains('expected 1 argument')
						&& result.output.contains('arena.Allocator')), '${case.name}: ${result.output}'
			}
		}
	}
}

fn test_allocator_context_routes_allocations_and_restores_nested_calls() {
	root := allocator_test_dir('runtime')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import arena
import strings

struct Item { value int }
struct Recovery { mut: message string }
struct Output {
mut:
	bytes []u8
	text string
	values map[string]int
	item &Item = unsafe { nil }
}

@[allocator]
fn fill(mut output Output, n int) {
	assert allocator.is_current()
	output.bytes = []u8{len: 128, init: u8(index)}
	mut builder := strings.new_builder(8)
	builder.write_string("value:")
	builder.write_string(n.str())
	output.text = builder.str()
	output.values = map[string]int{}
	for i in 0 .. 128 { output.values["key\${i}"] = i }
	output.item = &Item{value: n}
}

@[allocator]
fn middle(mut output Output, n int) { fill(mut output, n) }

@[allocator]
fn choose(mut output Output, target arena.Allocator, n int) {
	outer := allocator
	middle(target, mut output, n)
	assert outer.is_current()
}

@[allocator]
fn early(n int) int {
	assert allocator.is_current()
	if n > 0 { return [n].len }
	return 0
}

@[allocator]
fn returned_values(n int) []int { return []int{len: n, init: index} }

@[allocator]
fn sum(values ...int) int {
	assert allocator.is_current()
	mut total := 0
	for value in values {
		total += value
	}
	return total
}

@[allocator]
fn fail() { assert allocator.is_current(); panic("allocator panic") }

@[allocator]
fn worker(value int) int { assert allocator.is_current(); return [value, value].len }

@[allocator]
fn catch_failure(target arena.Allocator, mut recovery Recovery) {
	defer {
		if recovered := recover() { assert allocator.is_current(); recovery.message = recovered }
	}
	fail(target)
}

@[allocator]
fn exercise() {
	mut caller := arena.new()
	mut target := arena.new()
	defer { caller.free(); target.free() }
	mut output := Output{}
	choose(caller.allocator(), mut output, target.allocator(), 42)
	assert allocator.is_current()
	assert target.owns(output.bytes.data)
	assert target.owns(output.text.str)
	assert target.owns(output.item)
	assert target.owns(unsafe { &output.values["key127"] or { panic("missing") } })
	assert output.bytes[127] == 127 && output.text == "value:42"
	assert output.values["key127"] == 127 && output.item.value == 42
	assert early(target.allocator(), 1) == 1 && allocator.is_current()
	returned := returned_values(target.allocator(), 5)
	assert target.owns(returned.data) && returned[4] == 4
	assert sum() == 0 && sum(1, 2, 3) == 6
	numbers := [4, 5]
	assert sum(...numbers) == 9
	assert sum(target.allocator(), 6, 7) == 13 && allocator.is_current()
	mut recovery := Recovery{}
	catch_failure(caller.allocator(), target.allocator(), mut recovery)
	assert recovery.message == "allocator panic"
	assert allocator.is_current()
	// A selected function must also override an already pushed unrelated arena.
	caller.push()
	choose(arena.heap_allocator(), mut output, target.allocator(), 43)
	assert caller.is_current() && target.owns(output.bytes.data)
	caller.pop()
	// Both selections have released their active state on every exit path.
	target.reset()
	caller.reset()
	task := spawn worker(arena.heap_allocator(), 7)
	result := task.wait()
	assert result == 2
}

fn main() { exercise(arena.heap_allocator()) }
')!
	for gc in ['none', 'boehm'] {
		program := os.join_path(root, 'program_${gc}')
		compiled := os.exec([@VEXE, '-gc', gc, '-explicit-alloc', '-o', program, source])
		assert compiled.exit_code == 0, compiled.output
		ran := os.exec([program])
		assert ran.exit_code == 0, ran.output
	}
}

fn test_allocator_context_imports_and_function_values_keep_explicit_abi() {
	root := allocator_test_dir('imports')!
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(os.join_path(root, 'helper'))!
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "allocatorimports" }\n')!
	os.write_file(os.join_path(root, 'helper', 'helper.v'), 'module helper
import arena
@[allocator]
pub fn count[T](value T) int { assert allocator.is_current(); return [value].len }
@[allocator]
pub fn answer(n int) int { assert allocator.is_current(); return [n].len }
')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import arena
import helper
@[allocator]
fn exercise() {
	assert helper.count[int](7) == 1
	callback := helper.answer
	assert callback(arena.heap_allocator(), 42) == 1
	assert allocator.is_current()
}
fn main() { exercise(arena.heap_allocator()) }
')!
	program := os.join_path(root, 'program')
	for _ in 0 .. 2 {
		compiled := os.exec([@VEXE, '-gc', 'none', '-explicit-alloc', '-o', program, source])
		assert compiled.exit_code == 0, compiled.output
		ran := os.exec([program])
		assert ran.exit_code == 0, ran.output
	}
}

fn test_allocator_context_cached_module_keeps_parameter_abi() {
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'cc' }) or { return }
	root := allocator_test_dir('cache')!
	defer { os.rmdir_all(root) or {} }
	app := os.join_path(root, 'app')
	modules := os.join_path(root, 'modules')
	cache := os.join_path(root, 'cache')
	os.mkdir_all(app)!
	os.mkdir_all(os.join_path(modules, 'contextdep'))!
	os.write_file(os.join_path(app, 'v.mod'), 'Module { name: "allocatorcache" }\n')!
	os.write_file(os.join_path(modules, 'contextdep', 'contextdep.v'), 'module contextdep
import arena
@[allocator]
pub fn answer(n int) int { assert allocator.is_current(); values := [n, n + 1]; return values[1] }
')!
	environment := {
		'VFLAGS':                              ''
		'VOSARGS':                             ''
		'VMODULES':                            modules
		'V3CACHE':                             cache
		'V3PROGRAM_CACHE':                     '0'
		'V3_INTERNAL_CACHE_FORCE_SOURCE':      ''
		'V3_CACHE_FORCE_SOURCE':               ''
		'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
		'V3_DISABLE_UNCHANGED_BUILD_CACHE':    '1'
	}
	source := os.join_path(app, 'main.v')
	program := os.join_path(root, 'program')
	for phase in ['cold', 'warm'] {
		os.write_file(source, 'import arena
import contextdep
@[allocator]
fn exercise() {
	assert contextdep.answer(41) == 42
	callback := contextdep.answer
	assert callback(arena.heap_allocator(), 42) == 43
}
fn main() { exercise(arena.heap_allocator()) }
// ${phase}
')!
		compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-cc', cc, '-gc', 'none',
			'-no-retry-compilation', '-show-timings', '-path', '${modules}|@vlib', '-o', program,
			source], os.dir(@VEXE), environment)
		assert compiled.exit_code == 0, '${phase}: ${compiled.output}'
		assert os.walk_ext(cache, '.o').any(os.file_name(it).starts_with('contextdep_')), compiled.output
		if phase == 'warm' {
			headers := os.walk_ext(cache, '.vh').filter(os.file_name(it).starts_with('contextdep_'))
			assert headers.len > 0, compiled.output
			assert compiled.output.contains(os.file_name(headers[0])), compiled.output
			assert !compiled.output.contains('Caching module contextdep...'), compiled.output
		}
		ran := os.exec([program])
		assert ran.exit_code == 0, '${phase}: ${ran.output}'
	}
}

fn test_allocator_context_growth_uses_the_supplied_allocator() {
	root := allocator_test_dir('growth')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import arena
@[allocator]
fn append(mut values []int, n int) { values << n }
@[allocator]
fn exercise() {
	mut first := arena.new()
	mut second := arena.new()
	defer { first.free(); second.free() }
	mut values := []int{}
	append(first.allocator(), mut values, 1)
	assert first.owns(values.data)
	// Exhaust capacity so the next allocation is served by the second context.
	for values.len < values.cap { append(first.allocator(), mut values, 2) }
	append(second.allocator(), mut values, 3)
	assert second.owns(values.data) && !first.owns(values.data)
	assert values[0] == 1 && values.last() == 3
	first.reset()
	assert values[0] == 1 && values.last() == 3
}
fn main() { exercise(arena.heap_allocator()) }
')!
	program := os.join_path(root, 'program')
	compiled := os.exec([@VEXE, '-gc', 'none', '-explicit-alloc', '-o', program, source])
	assert compiled.exit_code == 0, compiled.output
	ran := os.exec([program])
	assert ran.exit_code == 0, ran.output
}

fn test_allocator_context_rejects_unsupported_modes() {
	root := allocator_test_dir('unsupported')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import arena
@[allocator]
fn exercise() { _ = [1, 2] }
fn main() { exercise(arena.heap_allocator()) }
')!
	for flags in [['-prealloc'], ['-gc', 'vgc'], ['-b', 'fastc']] {
		mut command := [@VEXE, '-explicit-alloc', '-o', os.join_path(root, 'unsupported.c')]
		command << flags
		command << source
		result := os.exec(command)
		assert result.exit_code != 0, '${flags}: ${result.output}'
		assert result.output.contains('allocator contexts') || result.output.contains('-explicit-alloc')
			|| result.output.contains('fastc support is not compiled'), '${flags}: ${result.output}'
	}
}
